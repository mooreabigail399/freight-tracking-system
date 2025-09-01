;; Payment Processor Smart Contract
;; Handles automated payments for freight services based on delivery confirmation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_PAYMENT_NOT_FOUND (err u201))
(define-constant ERR_INSUFFICIENT_FUNDS (err u202))
(define-constant ERR_PAYMENT_ALREADY_PROCESSED (err u203))
(define-constant ERR_SHIPMENT_NOT_DELIVERED (err u204))
(define-constant ERR_INVALID_AMOUNT (err u205))

;; Data variables
(define-data-var contract-balance uint u0)

;; Payment status options
(define-constant PAYMENT_PENDING u0)
(define-constant PAYMENT_ESCROWED u1)
(define-constant PAYMENT_RELEASED u2)
(define-constant PAYMENT_REFUNDED u3)

;; Data structures
(define-map payments
    { payment-id: uint }
    {
        payer: principal,
        recipient: principal,
        shipment-id: uint,
        amount: uint,
        status: uint,
        created-at: uint,
        processed-at: (optional uint)
    }
)

(define-map shipment-payments
    { shipment-id: uint }
    { payment-id: uint }
)

(define-map user-balances
    { user: principal }
    { balance: uint }
)

;; Public functions

;; Create payment escrow for shipment
(define-public (create-payment (shipment-id uint) (recipient principal) (amount uint))
    (let ((payment-id (+ (fold + (map get-payment-id (list u1 u2 u3 u4 u5)) u0) u1)))
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (is-none (map-get? shipment-payments { shipment-id: shipment-id })) ERR_PAYMENT_ALREADY_PROCESSED)
        (asserts! (>= (get-user-balance tx-sender) amount) ERR_INSUFFICIENT_FUNDS)
        
        ;; Transfer funds to escrow
        (try! (transfer-from-user tx-sender amount))
        
        ;; Create payment record
        (map-set payments
            { payment-id: payment-id }
            {
                payer: tx-sender,
                recipient: recipient,
                shipment-id: shipment-id,
                amount: amount,
                status: PAYMENT_ESCROWED,
                created-at: stacks-block-height,
                processed-at: none
            }
        )
        
        (map-set shipment-payments
            { shipment-id: shipment-id }
            { payment-id: payment-id }
        )
        
        (var-set contract-balance (+ (var-get contract-balance) amount))
        (ok payment-id)
    )
)

;; Release payment upon delivery confirmation
(define-public (release-payment (shipment-id uint))
    (let ((payment-record (unwrap! (get-payment-by-shipment shipment-id) ERR_PAYMENT_NOT_FOUND))
          (payment-id (get payment-id payment-record))
          (payment (unwrap! (map-get? payments { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND)))
        
        (asserts! (is-eq (get status payment) PAYMENT_ESCROWED) ERR_PAYMENT_ALREADY_PROCESSED)
        (asserts! (or (is-eq tx-sender (get payer payment)) (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
        
        ;; Transfer payment to recipient
        (unwrap! (transfer-to-user (get recipient payment) (get amount payment)) ERR_INSUFFICIENT_FUNDS)
        
        ;; Update payment status
        (map-set payments
            { payment-id: payment-id }
            (merge payment { 
                status: PAYMENT_RELEASED,
                processed-at: (some stacks-block-height)
            })
        )
        
        (var-set contract-balance (- (var-get contract-balance) (get amount payment)))
        (ok true)
    )
)

;; Refund payment if shipment is cancelled
(define-public (refund-payment (shipment-id uint))
    (let ((payment-record (unwrap! (get-payment-by-shipment shipment-id) ERR_PAYMENT_NOT_FOUND))
          (payment-id (get payment-id payment-record))
          (payment (unwrap! (map-get? payments { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND)))
        
        (asserts! (is-eq (get status payment) PAYMENT_ESCROWED) ERR_PAYMENT_ALREADY_PROCESSED)
        (asserts! (or (is-eq tx-sender (get payer payment)) (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
        
        ;; Refund to payer
        (unwrap! (transfer-to-user (get payer payment) (get amount payment)) ERR_INSUFFICIENT_FUNDS)
        
        ;; Update payment status
        (map-set payments
            { payment-id: payment-id }
            (merge payment { 
                status: PAYMENT_REFUNDED,
                processed-at: (some stacks-block-height)
            })
        )
        
        (var-set contract-balance (- (var-get contract-balance) (get amount payment)))
        (ok true)
    )
)

;; Deposit funds to user balance
(define-public (deposit-funds (amount uint))
    (begin
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        ;; In a real implementation, this would handle STX transfers
        ;; For this demo, we'll simulate depositing funds
        (let ((current-balance (get-user-balance tx-sender)))
            (map-set user-balances
                { user: tx-sender }
                { balance: (+ current-balance amount) }
            )
        )
        (ok true)
    )
)

;; Withdraw funds from user balance
(define-public (withdraw-funds (amount uint))
    (let ((current-balance (get-user-balance tx-sender)))
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
        
        (map-set user-balances
            { user: tx-sender }
            { balance: (- current-balance amount) }
        )
        ;; In a real implementation, this would transfer STX to the user
        (ok true)
    )
)

;; Read-only functions

;; Get payment details
(define-read-only (get-payment (payment-id uint))
    (map-get? payments { payment-id: payment-id })
)

;; Get payment by shipment ID
(define-read-only (get-payment-by-shipment (shipment-id uint))
    (map-get? shipment-payments { shipment-id: shipment-id })
)

;; Get user balance
(define-read-only (get-user-balance (user principal))
    (default-to u0 (get balance (map-get? user-balances { user: user })))
)

;; Get contract balance
(define-read-only (get-contract-balance)
    (var-get contract-balance)
)

;; Check if payment is processed
(define-read-only (is-payment-processed (shipment-id uint))
    (match (get-payment-by-shipment shipment-id)
        payment-record
        (match (get-payment (get payment-id payment-record))
            payment (not (is-eq (get status payment) PAYMENT_ESCROWED))
            false
        )
        false
    )
)

;; Private functions

;; Transfer funds from user balance
(define-private (transfer-from-user (user principal) (amount uint))
    (let ((current-balance (get-user-balance user)))
        (if (>= current-balance amount)
            (begin
                (map-set user-balances
                    { user: user }
                    { balance: (- current-balance amount) }
                )
                (ok true)
            )
            ERR_INSUFFICIENT_FUNDS
        )
    )
)

;; Transfer funds to user balance
(define-private (transfer-to-user (user principal) (amount uint))
    (let ((current-balance (get-user-balance user)))
        (map-set user-balances
            { user: user }
            { balance: (+ current-balance amount) }
        )
        (ok true)
    )
)

;; Helper function to get payment ID (simplified)
(define-private (get-payment-id (x uint))
    x
)

