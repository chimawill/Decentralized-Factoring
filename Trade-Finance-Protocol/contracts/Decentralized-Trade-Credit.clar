;; Global Trade Invoice Token Smart Contract
;; A decentralized system for tokenizing trade invoices and facilitating trade finance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-invoice-paid (err u105))
(define-constant err-invoice-cancelled (err u106))
(define-constant err-invalid-status (err u107))
(define-constant err-insufficient-balance (err u108))
(define-constant err-invalid-input (err u109))

;; Invoice Status
(define-constant status-pending u1)
(define-constant status-approved u2)
(define-constant status-financed u3)
(define-constant status-paid u4)
(define-constant status-cancelled u5)

;; Data Variables
(define-data-var invoice-counter uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (250 basis points)

;; Data Maps

;; Invoice Details
(define-map invoices
    uint
    {
        issuer: principal,
        buyer: principal,
        amount: uint,
        currency: (string-ascii 10),
        issue-date: uint,
        due-date: uint,
        status: uint,
        description: (string-utf8 256),
        invoice-number: (string-ascii 50)
    }
)

;; Invoice Financing
(define-map invoice-financing
    uint
    {
        financier: (optional principal),
        financed-amount: uint,
        interest-rate: uint,
        finance-date: (optional uint)
    }
)

;; Invoice Payments
(define-map invoice-payments
    uint
    {
        paid-amount: uint,
        payment-date: (optional uint),
        remaining-amount: uint
    }
)

;; User Balances (for platform internal accounting)
(define-map user-balances principal uint)

;; Platform Fee Collection
(define-map collected-fees principal uint)

;; Read-only functions

(define-read-only (get-invoice (invoice-id uint))
    (map-get? invoices invoice-id)
)

(define-read-only (get-invoice-financing (invoice-id uint))
    (map-get? invoice-financing invoice-id)
)

(define-read-only (get-invoice-payment (invoice-id uint))
    (map-get? invoice-payments invoice-id)
)

(define-read-only (get-user-balance (user principal))
    (default-to u0 (map-get? user-balances user))
)

(define-read-only (get-invoice-counter)
    (var-get invoice-counter)
)

(define-read-only (get-platform-fee-percentage)
    (var-get platform-fee-percentage)
)

(define-read-only (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-read-only (get-collected-fees (user principal))
    (default-to u0 (map-get? collected-fees user))
)

;; Private functions

(define-private (is-invoice-owner (invoice-id uint) (user principal))
    (match (map-get? invoices invoice-id)
        invoice (is-eq (get issuer invoice) user)
        false
    )
)

(define-private (is-invoice-buyer (invoice-id uint) (user principal))
    (match (map-get? invoices invoice-id)
        invoice (is-eq (get buyer invoice) user)
        false
    )
)

;; Validation functions
(define-private (is-valid-principal (principal-to-check principal))
    (not (is-eq principal-to-check tx-sender))
)

(define-private (is-valid-currency (currency (string-ascii 10)))
    (and 
        (> (len currency) u0)
        (<= (len currency) u10)
    )
)

(define-private (is-valid-description (description (string-utf8 256)))
    (<= (len description) u256)
)

(define-private (is-valid-invoice-number (invoice-number (string-ascii 50)))
    (and
        (> (len invoice-number) u0)
        (<= (len invoice-number) u50)
    )
)

(define-private (is-valid-interest-rate (rate uint))
    (<= rate u10000) ;; Max 100% interest rate (10000 basis points)
)

;; Public functions

;; Create a new invoice
(define-public (create-invoice 
    (buyer principal)
    (amount uint)
    (currency (string-ascii 10))
    (due-date uint)
    (description (string-utf8 256))
    (invoice-number (string-ascii 50))
)
    (let
        (
            (new-invoice-id (+ (var-get invoice-counter) u1))
            (current-block stacks-block-height)
        )
        ;; Validate inputs
        (asserts! (is-valid-principal buyer) err-invalid-input)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (is-valid-currency currency) err-invalid-input)
        (asserts! (> due-date current-block) err-invalid-status)
        (asserts! (is-valid-description description) err-invalid-input)
        (asserts! (is-valid-invoice-number invoice-number) err-invalid-input)
        
        (map-set invoices new-invoice-id
            {
                issuer: tx-sender,
                buyer: buyer,
                amount: amount,
                currency: currency,
                issue-date: current-block,
                due-date: due-date,
                status: status-pending,
                description: description,
                invoice-number: invoice-number
            }
        )
        
        (map-set invoice-financing new-invoice-id
            {
                financier: none,
                financed-amount: u0,
                interest-rate: u0,
                finance-date: none
            }
        )
        
        (map-set invoice-payments new-invoice-id
            {
                paid-amount: u0,
                payment-date: none,
                remaining-amount: amount
            }
        )
        
        (var-set invoice-counter new-invoice-id)
        (ok new-invoice-id)
    )
)

;; Approve invoice (by buyer)
(define-public (approve-invoice (invoice-id uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
        )
        (asserts! (is-eq (get buyer invoice) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status invoice) status-pending) err-invalid-status)
        
        (map-set invoices invoice-id
            (merge invoice { status: status-approved })
        )
        (ok true)
    )
)

;; Finance an invoice (by financier)
(define-public (finance-invoice 
    (invoice-id uint)
    (financed-amount uint)
    (interest-rate uint)
)
    (let
        (
            (invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
            (financing (unwrap! (map-get? invoice-financing invoice-id) err-not-found))
        )
        (asserts! (is-eq (get status invoice) status-approved) err-invalid-status)
        (asserts! (> financed-amount u0) err-invalid-amount)
        (asserts! (<= financed-amount (get amount invoice)) err-invalid-amount)
        (asserts! (is-valid-interest-rate interest-rate) err-invalid-input)
        
        (map-set invoice-financing invoice-id
            {
                financier: (some tx-sender),
                financed-amount: financed-amount,
                interest-rate: interest-rate,
                finance-date: (some stacks-block-height)
            }
        )
        
        (map-set invoices invoice-id
            (merge invoice { status: status-financed })
        )
        
        ;; Transfer financed amount to issuer
        (map-set user-balances (get issuer invoice)
            (+ (get-user-balance (get issuer invoice)) financed-amount)
        )
        
        (ok true)
    )
)

;; Make payment on invoice (by buyer)
(define-public (pay-invoice (invoice-id uint) (payment-amount uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
            (payment (unwrap! (map-get? invoice-payments invoice-id) err-not-found))
            (financing (unwrap! (map-get? invoice-financing invoice-id) err-not-found))
            (new-paid-amount (+ (get paid-amount payment) payment-amount))
            (new-remaining (- (get remaining-amount payment) payment-amount))
            (platform-fee (calculate-platform-fee payment-amount))
            (net-payment (- payment-amount platform-fee))
        )
        (asserts! (is-eq (get buyer invoice) tx-sender) err-unauthorized)
        (asserts! (not (is-eq (get status invoice) status-paid)) err-invoice-paid)
        (asserts! (not (is-eq (get status invoice) status-cancelled)) err-invoice-cancelled)
        (asserts! (> payment-amount u0) err-invalid-amount)
        (asserts! (<= payment-amount (get remaining-amount payment)) err-invalid-amount)
        
        ;; Update payment record
        (map-set invoice-payments invoice-id
            {
                paid-amount: new-paid-amount,
                payment-date: (some stacks-block-height),
                remaining-amount: new-remaining
            }
        )
        
        ;; If fully paid, update status
        (if (is-eq new-remaining u0)
            (map-set invoices invoice-id
                (merge invoice { status: status-paid })
            )
            true
        )
        
        ;; Distribute payment to financier or issuer
        (match (get financier financing)
            financier-principal 
                (begin
                    (map-set user-balances financier-principal
                        (+ (get-user-balance financier-principal) net-payment)
                    )
                    (map-set collected-fees contract-owner
                        (+ (get-collected-fees contract-owner) platform-fee)
                    )
                )
            (begin
                (map-set user-balances (get issuer invoice)
                    (+ (get-user-balance (get issuer invoice)) net-payment)
                )
                (map-set collected-fees contract-owner
                    (+ (get-collected-fees contract-owner) platform-fee)
                )
            )
        )
        
        (ok true)
    )
)

;; Cancel invoice (by issuer only if not financed)
(define-public (cancel-invoice (invoice-id uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
            (financing (unwrap! (map-get? invoice-financing invoice-id) err-not-found))
        )
        (asserts! (is-eq (get issuer invoice) tx-sender) err-unauthorized)
        (asserts! (is-none (get financier financing)) err-invalid-status)
        (asserts! (not (is-eq (get status invoice) status-paid)) err-invoice-paid)
        
        (map-set invoices invoice-id
            (merge invoice { status: status-cancelled })
        )
        (ok true)
    )
)

;; Withdraw balance
(define-public (withdraw-balance (amount uint))
    (let
        (
            (current-balance (get-user-balance tx-sender))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set user-balances tx-sender (- current-balance amount))
        (ok true)
    )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee-percentage uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee-percentage u1000) err-invalid-amount) ;; Max 10%
        (var-set platform-fee-percentage new-fee-percentage)
        (ok true)
    )
)

;; Withdraw collected fees (owner only)
(define-public (withdraw-platform-fees (amount uint))
    (let
        (
            (collected (get-collected-fees contract-owner))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= collected amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set collected-fees contract-owner (- collected amount))
        (ok true)
    )
)