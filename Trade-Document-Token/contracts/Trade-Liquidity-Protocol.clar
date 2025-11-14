;; TradeFlow Protocol - Decentralized Invoice Financing & Supply Chain Management
;; 
;; A blockchain-based trade finance platform that enables:
;; - Digital invoice creation and tokenization for global trade
;; - Real-time shipment tracking with milestone verification
;; - Instant invoice financing and factoring services
;; - Automated payment settlements with escrow protection
;; - Multi-party reputation and credit scoring system
;; - Dispute resolution and trade arbitration
;;
;; This protocol bridges traditional trade finance with DeFi, allowing
;; importers, exporters, logistics providers, and financial institutions
;; to collaborate on a transparent, immutable ledger.

;; CONSTANTS - Configuration & Limits
(define-constant protocol-administrator tx-sender)
(define-constant default-reputation-points u100)
(define-constant maximum-platform-fee-basis-points u1000)
(define-constant basis-points-denominator u10000)
(define-constant reputation-increase-per-trade 10)
(define-constant maximum-shipment-milestones u10)

;; ERROR CODES - Validation & Authorization
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-INVOICE-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-DUPLICATE-INVOICE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-INVOICE-ALREADY-PAID (err u105))
(define-constant ERR-INVOICE-CANCELLED (err u106))
(define-constant ERR-INVALID-STATUS-TRANSITION (err u107))
(define-constant ERR-INSUFFICIENT-BALANCE (err u108))
(define-constant ERR-INVALID-COUNTERPARTY (err u109))
(define-constant ERR-FINANCING-NOT-FOUND (err u110))
(define-constant ERR-FINANCING-ALREADY-REPAID (err u111))
(define-constant ERR-EXPIRED-DUE-DATE (err u112))
(define-constant ERR-SHIPMENT-NOT-INITIALIZED (err u113))
(define-constant ERR-INVALID-INPUT (err u114))

;; STATUS ENUMERATIONS
(define-constant STATUS-DRAFT u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-IN-TRANSIT u2)
(define-constant STATUS-DELIVERED u3)
(define-constant STATUS-SETTLED u4)
(define-constant STATUS-CANCELLED u5)
(define-constant STATUS-UNDER-DISPUTE u6)

;; STATE VARIABLES - Platform Configuration

(define-data-var total-invoices-created uint u0)
(define-data-var platform-fee-basis-points uint u250) ;; 2.5% default platform fee

;; DATA STRUCTURES - Core Entities
;; Primary invoice record with complete trade details
(define-map trade-invoices
    uint
    {
        unique-invoice-identifier: uint,
        exporter-address: principal,
        importer-address: principal,
        invoice-total-amount: uint,
        settlement-currency-code: (string-ascii 10),
        goods-description: (string-utf8 500),
        current-invoice-status: uint,
        invoice-creation-block: uint,
        payment-due-block: uint,
        settlement-completion-block: (optional uint),
        assigned-logistics-provider: (optional principal),
        shipment-tracking-identifier: (optional (string-ascii 100))
    }
)

;; Payment transaction records for audit trail
(define-map invoice-settlement-records
    uint
    {
        paying-party-address: principal,
        transferred-amount: uint,
        settlement-block-height: uint,
        blockchain-transaction-id: (optional (buff 32))
    }
)

;; Multi-role user profile with reputation metrics
(define-map participant-profiles
    principal
    {
        registered-as-exporter: bool,
        registered-as-importer: bool,
        registered-as-logistics: bool,
        registered-as-financier: bool,
        accumulated-reputation-points: uint,
        completed-trades-count: uint
    }
)

;; Invoice financing arrangements and terms
(define-map active-financing-agreements
    uint
    {
        financing-institution-address: principal,
        advanced-principal-amount: uint,
        annual-interest-rate-basis-points: uint,
        financing-initiation-block: uint,
        repayment-completed-flag: bool
    }
)

;; Real-time shipment location and status tracking
(define-map logistics-tracking-data
    uint
    {
        present-geographic-location: (string-utf8 200),
        last-tracking-update-block: uint,
        projected-arrival-block: uint,
        journey-milestone-log: (list 10 (string-utf8 200))
    }
)

;; ========================================
;; READ-ONLY FUNCTIONS - Public Queries
;; ========================================

(define-read-only (fetch-invoice-details (invoice-identifier uint))
    (map-get? trade-invoices invoice-identifier)
)

(define-read-only (fetch-settlement-record (invoice-identifier uint))
    (map-get? invoice-settlement-records invoice-identifier)
)

(define-read-only (fetch-participant-profile (user-address principal))
    (default-to 
        {
            registered-as-exporter: false,
            registered-as-importer: false,
            registered-as-logistics: false,
            registered-as-financier: false,
            accumulated-reputation-points: u0,
            completed-trades-count: u0
        }
        (map-get? participant-profiles user-address)
    )
)

(define-read-only (fetch-financing-agreement (invoice-identifier uint))
    (map-get? active-financing-agreements invoice-identifier)
)

(define-read-only (fetch-shipment-tracking (invoice-identifier uint))
    (map-get? logistics-tracking-data invoice-identifier)
)

(define-read-only (get-total-invoices-issued)
    (var-get total-invoices-created)
)

(define-read-only (get-current-platform-fee-rate)
    (var-get platform-fee-basis-points)
)

(define-read-only (compute-platform-fee (transaction-amount uint))
    (/ (* transaction-amount (var-get platform-fee-basis-points)) basis-points-denominator)
)

(define-read-only (verify-invoice-is-active (invoice-identifier uint))
    (match (map-get? trade-invoices invoice-identifier)
        invoice-record
            (and 
                (< (get current-invoice-status invoice-record) STATUS-SETTLED)
                (not (is-eq (get current-invoice-status invoice-record) STATUS-CANCELLED))
            )
        false
    )
)

(define-read-only (check-invoice-eligibility-for-financing (invoice-identifier uint))
    (match (map-get? trade-invoices invoice-identifier)
        invoice-record
            (and
                (is-eq (get current-invoice-status invoice-record) STATUS-APPROVED)
                (is-none (map-get? active-financing-agreements invoice-identifier))
            )
        false
    )
)

(define-read-only (calculate-net-payment-after-fees (gross-amount uint))
    (let (
        (computed-fee (compute-platform-fee gross-amount))
    )
        {
            net-to-exporter: (- gross-amount computed-fee),
            platform-fee-amount: computed-fee,
            gross-invoice-total: gross-amount
        }
    )
)

;; PRIVATE HELPER FUNCTIONS
(define-private (generate-next-invoice-id)
    (let ((current-total (var-get total-invoices-created)))
        (var-set total-invoices-created (+ current-total u1))
        current-total
    )
)

(define-private (adjust-participant-reputation (user-address principal) (reputation-delta int))
    (let (
        (existing-profile (fetch-participant-profile user-address))
        (current-points (get accumulated-reputation-points existing-profile))
        (updated-points (if (> reputation-delta 0)
            (+ current-points (to-uint reputation-delta))
            (if (>= current-points (to-uint (* reputation-delta -1)))
                (- current-points (to-uint (* reputation-delta -1)))
                u0
            )
        ))
    )
        (map-set participant-profiles user-address
            (merge existing-profile { 
                accumulated-reputation-points: updated-points,
                completed-trades-count: (+ (get completed-trades-count existing-profile) u1)
            })
        )
    )
)

(define-private (validate-status-transition (current-state uint) (target-state uint))
    (or
        ;; Draft can move to Approved or Cancelled
        (and (is-eq current-state STATUS-DRAFT) 
             (or (is-eq target-state STATUS-APPROVED) (is-eq target-state STATUS-CANCELLED)))
        ;; Approved can move to In-Transit, Settled, Cancelled, or Disputed
        (and (is-eq current-state STATUS-APPROVED) 
             (or (is-eq target-state STATUS-IN-TRANSIT) 
                 (is-eq target-state STATUS-SETTLED)
                 (is-eq target-state STATUS-CANCELLED)
                 (is-eq target-state STATUS-UNDER-DISPUTE)))
        ;; In-Transit can move to Delivered or Disputed
        (and (is-eq current-state STATUS-IN-TRANSIT) 
             (or (is-eq target-state STATUS-DELIVERED) (is-eq target-state STATUS-UNDER-DISPUTE)))
        ;; Delivered can move to Settled or Disputed
        (and (is-eq current-state STATUS-DELIVERED) 
             (or (is-eq target-state STATUS-SETTLED) (is-eq target-state STATUS-UNDER-DISPUTE)))
    )
)

(define-private (ensure-authorized-party (invoice-identifier uint) (user-address principal))
    (match (map-get? trade-invoices invoice-identifier)
        invoice-record
            (or
                (is-eq user-address (get exporter-address invoice-record))
                (is-eq user-address (get importer-address invoice-record))
                (match (get assigned-logistics-provider invoice-record)
                    logistics-principal (is-eq user-address logistics-principal)
                    false
                )
            )
        false
    )
)

;; Validation helper for string inputs
(define-private (validate-string-not-empty (input (string-utf8 500)))
    (> (len input) u0)
)

(define-private (validate-ascii-not-empty (input (string-ascii 100)))
    (> (len input) u0)
)

;; PUBLIC FUNCTIONS - User Registration
(define-public (register-as-trade-participant 
    (enable-exporter-role bool) 
    (enable-importer-role bool) 
    (enable-logistics-role bool) 
    (enable-financier-role bool))
    (ok (map-set participant-profiles tx-sender
        {
            registered-as-exporter: enable-exporter-role,
            registered-as-importer: enable-importer-role,
            registered-as-logistics: enable-logistics-role,
            registered-as-financier: enable-financier-role,
            accumulated-reputation-points: default-reputation-points,
            completed-trades-count: u0
        }
    ))
)

;; PUBLIC FUNCTIONS - Invoice Lifecycle
(define-public (issue-trade-invoice 
    (importing-party-address principal)
    (total-invoice-amount uint)
    (currency-code (string-ascii 10))
    (merchandise-description (string-utf8 500))
    (payment-deadline-block uint)
)
    (let (
        (newly-generated-id (generate-next-invoice-id))
    )
        ;; Input validation
        (asserts! (> total-invoice-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (not (is-eq tx-sender importing-party-address)) ERR-INVALID-COUNTERPARTY)
        (asserts! (> payment-deadline-block stacks-block-height) ERR-EXPIRED-DUE-DATE)
        (asserts! (> (len currency-code) u0) ERR-INVALID-INPUT)
        (asserts! (validate-string-not-empty merchandise-description) ERR-INVALID-INPUT)
        
        (map-set trade-invoices newly-generated-id
            {
                unique-invoice-identifier: newly-generated-id,
                exporter-address: tx-sender,
                importer-address: importing-party-address,
                invoice-total-amount: total-invoice-amount,
                settlement-currency-code: currency-code,
                goods-description: merchandise-description,
                current-invoice-status: STATUS-DRAFT,
                invoice-creation-block: stacks-block-height,
                payment-due-block: payment-deadline-block,
                settlement-completion-block: none,
                assigned-logistics-provider: none,
                shipment-tracking-identifier: none
            }
        )
        (ok newly-generated-id)
    )
)

(define-public (approve-issued-invoice (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get importer-address invoice-record)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-invoice-status invoice-record) STATUS-DRAFT) ERR-INVALID-STATUS-TRANSITION)
        
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { current-invoice-status: STATUS-APPROVED })
        )
        (ok true)
    )
)

(define-public (initiate-shipment-tracking 
    (invoice-identifier uint)
    (tracking-reference-number (string-ascii 100))
    (origin-location (string-utf8 200))
    (expected-delivery-block uint)
)
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
    )
        ;; Input validation
        (asserts! (is-eq tx-sender (get exporter-address invoice-record)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (>= (get current-invoice-status invoice-record) STATUS-APPROVED) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (< (get current-invoice-status invoice-record) STATUS-SETTLED) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (validate-ascii-not-empty tracking-reference-number) ERR-INVALID-INPUT)
        (asserts! (validate-string-not-empty origin-location) ERR-INVALID-INPUT)
        (asserts! (> expected-delivery-block stacks-block-height) ERR-INVALID-INPUT)
        
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { 
                current-invoice-status: STATUS-IN-TRANSIT,
                shipment-tracking-identifier: (some tracking-reference-number),
                assigned-logistics-provider: (some tx-sender)
            })
        )
        
        (map-set logistics-tracking-data invoice-identifier
            {
                present-geographic-location: origin-location,
                last-tracking-update-block: stacks-block-height,
                projected-arrival-block: expected-delivery-block,
                journey-milestone-log: (list origin-location)
            }
        )
        (ok true)
    )
)

(define-public (update-shipment-location
    (invoice-identifier uint)
    (new-location-description (string-utf8 200))
)
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
        (tracking-record (unwrap! (map-get? logistics-tracking-data invoice-identifier) ERR-SHIPMENT-NOT-INITIALIZED))
    )
        (asserts! (ensure-authorized-party invoice-identifier tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-invoice-status invoice-record) STATUS-IN-TRANSIT) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (validate-string-not-empty new-location-description) ERR-INVALID-INPUT)
        
        (map-set logistics-tracking-data invoice-identifier
            (merge tracking-record {
                present-geographic-location: new-location-description,
                last-tracking-update-block: stacks-block-height,
                journey-milestone-log: (unwrap-panic (as-max-len? 
                    (append (get journey-milestone-log tracking-record) new-location-description) 
                    u10))
            })
        )
        (ok true)
    )
)

(define-public (confirm-goods-received (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get importer-address invoice-record)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-invoice-status invoice-record) STATUS-IN-TRANSIT) ERR-INVALID-STATUS-TRANSITION)
        
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { current-invoice-status: STATUS-DELIVERED })
        )
        (ok true)
    )
)

;; PUBLIC FUNCTIONS - Payment Settlement
(define-public (settle-invoice-payment (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
        (gross-invoice-total (get invoice-total-amount invoice-record))
        (calculated-platform-fee (compute-platform-fee gross-invoice-total))
        (net-exporter-payment (- gross-invoice-total calculated-platform-fee))
    )
        (asserts! (is-eq tx-sender (get importer-address invoice-record)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (>= (get current-invoice-status invoice-record) STATUS-APPROVED) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (< (get current-invoice-status invoice-record) STATUS-SETTLED) ERR-INVALID-STATUS-TRANSITION)
        
        ;; Execute payment transfer to exporter
        (try! (stx-transfer? net-exporter-payment tx-sender (get exporter-address invoice-record)))
        
        ;; Collect platform commission
        (try! (stx-transfer? calculated-platform-fee tx-sender protocol-administrator))
        
        ;; Mark invoice as settled
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { 
                current-invoice-status: STATUS-SETTLED,
                settlement-completion-block: (some stacks-block-height)
            })
        )
        
        ;; Archive settlement transaction
        (map-set invoice-settlement-records invoice-identifier
            {
                paying-party-address: tx-sender,
                transferred-amount: gross-invoice-total,
                settlement-block-height: stacks-block-height,
                blockchain-transaction-id: none
            }
        )
        
        ;; Reward reputation to both trading parties
        (adjust-participant-reputation (get exporter-address invoice-record) reputation-increase-per-trade)
        (adjust-participant-reputation tx-sender reputation-increase-per-trade)
        
        (ok true)
    )
)

;; PUBLIC FUNCTIONS - Trade Finance
(define-public (arrange-invoice-financing 
    (invoice-identifier uint)
    (financial-institution principal)
    (interest-rate-basis-points uint)
)
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
        (full-invoice-value (get invoice-total-amount invoice-record))
        (interest-deduction (/ (* full-invoice-value interest-rate-basis-points) basis-points-denominator))
        (advanced-amount-to-exporter (- full-invoice-value interest-deduction))
        (financier-profile (fetch-participant-profile financial-institution))
    )
        ;; Input validation
        (asserts! (is-eq tx-sender (get exporter-address invoice-record)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (check-invoice-eligibility-for-financing invoice-identifier) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (> interest-rate-basis-points u0) ERR-INVALID-AMOUNT)
        (asserts! (not (is-eq financial-institution tx-sender)) ERR-INVALID-COUNTERPARTY)
        (asserts! (get registered-as-financier financier-profile) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Transfer discounted amount from financier to exporter
        (try! (stx-transfer? advanced-amount-to-exporter financial-institution tx-sender))
        
        ;; Register financing arrangement
        (map-set active-financing-agreements invoice-identifier
            {
                financing-institution-address: financial-institution,
                advanced-principal-amount: advanced-amount-to-exporter,
                annual-interest-rate-basis-points: interest-rate-basis-points,
                financing-initiation-block: stacks-block-height,
                repayment-completed-flag: false
            }
        )
        
        (ok true)
    )
)

(define-public (complete-financing-repayment (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
        (financing-agreement (unwrap! (map-get? active-financing-agreements invoice-identifier) ERR-FINANCING-NOT-FOUND))
    )
        (asserts! (is-eq (get current-invoice-status invoice-record) STATUS-SETTLED) ERR-INVALID-STATUS-TRANSITION)
        (asserts! (not (get repayment-completed-flag financing-agreement)) ERR-FINANCING-ALREADY-REPAID)
        
        ;; Transfer full invoice value to financing institution
        (try! (stx-transfer? 
            (get invoice-total-amount invoice-record) 
            (get importer-address invoice-record) 
            (get financing-institution-address financing-agreement)))
        
        ;; Mark financing as repaid
        (map-set active-financing-agreements invoice-identifier
            (merge financing-agreement { repayment-completed-flag: true })
        )
        
        (ok true)
    )
)

;; PUBLIC FUNCTIONS - Dispute & Cancellation
(define-public (cancel-pending-invoice (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
    )
        (asserts! 
            (or 
                (is-eq tx-sender (get exporter-address invoice-record))
                (is-eq tx-sender (get importer-address invoice-record))
            ) 
            ERR-UNAUTHORIZED-ACCESS
        )
        (asserts! (< (get current-invoice-status invoice-record) STATUS-IN-TRANSIT) ERR-INVALID-STATUS-TRANSITION)
        
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { current-invoice-status: STATUS-CANCELLED })
        )
        (ok true)
    )
)

(define-public (file-invoice-dispute (invoice-identifier uint))
    (let (
        (invoice-record (unwrap! (map-get? trade-invoices invoice-identifier) ERR-INVOICE-NOT-FOUND))
    )
        (asserts! 
            (or 
                (is-eq tx-sender (get exporter-address invoice-record))
                (is-eq tx-sender (get importer-address invoice-record))
            ) 
            ERR-UNAUTHORIZED-ACCESS
        )
        (asserts! (< (get current-invoice-status invoice-record) STATUS-SETTLED) ERR-INVALID-STATUS-TRANSITION)
        
        (map-set trade-invoices invoice-identifier
            (merge invoice-record { current-invoice-status: STATUS-UNDER-DISPUTE })
        )
        (ok true)
    )
)

;; ADMIN FUNCTIONS - Platform Governance
(define-public (adjust-platform-fee-rate (new-fee-basis-points uint))
    (begin
        (asserts! (is-eq tx-sender protocol-administrator) ERR-OWNER-ONLY)
        (asserts! (<= new-fee-basis-points maximum-platform-fee-basis-points) ERR-INVALID-AMOUNT)
        (var-set platform-fee-basis-points new-fee-basis-points)
        (ok true)
    )
)