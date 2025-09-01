;; Freight Tracker Smart Contract
;; Manages shipment tracking, delivery confirmation, and status updates

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_SHIPMENT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_SHIPMENT_ALREADY_EXISTS (err u103))
(define-constant ERR_DELIVERY_CONFIRMED (err u104))

;; Data variables
(define-data-var next-shipment-id uint u1)

;; Shipment status options
(define-constant STATUS_CREATED u0)
(define-constant STATUS_IN_TRANSIT u1)
(define-constant STATUS_DELIVERED u2)
(define-constant STATUS_CANCELLED u3)

;; Data structures
(define-map shipments
    { shipment-id: uint }
    {
        sender: principal,
        recipient: principal,
        carrier: principal,
        origin: (string-ascii 50),
        destination: (string-ascii 50),
        status: uint,
        weight: uint,
        value: uint,
        created-at: uint,
        delivered-at: (optional uint)
    }
)

(define-map carrier-authorizations
    { carrier: principal, shipment-id: uint }
    { authorized: bool }
)

;; Public functions

;; Create new shipment
(define-public (create-shipment (recipient principal) 
                               (carrier principal)
                               (origin (string-ascii 50))
                               (destination (string-ascii 50))
                               (weight uint)
                               (value uint))
    (let ((shipment-id (var-get next-shipment-id)))
        (asserts! (is-none (map-get? shipments { shipment-id: shipment-id })) ERR_SHIPMENT_ALREADY_EXISTS)
        (map-set shipments
            { shipment-id: shipment-id }
            {
                sender: tx-sender,
                recipient: recipient,
                carrier: carrier,
                origin: origin,
                destination: destination,
                status: STATUS_CREATED,
                weight: weight,
                value: value,
                created-at: stacks-block-height,
                delivered-at: none
            }
        )
        (map-set carrier-authorizations
            { carrier: carrier, shipment-id: shipment-id }
            { authorized: true }
        )
        (var-set next-shipment-id (+ shipment-id u1))
        (ok shipment-id)
    )
)

;; Update shipment status (carrier only)
(define-public (update-status (shipment-id uint) (new-status uint))
    (let ((shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND)))
        (asserts! (is-authorized-carrier tx-sender shipment-id) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq (get status shipment) STATUS_DELIVERED)) ERR_DELIVERY_CONFIRMED)
        (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)
        (map-set shipments
            { shipment-id: shipment-id }
            (merge shipment { status: new-status })
        )
        (ok true)
    )
)

;; Confirm delivery (carrier only)
(define-public (confirm-delivery (shipment-id uint))
    (let ((shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND)))
        (asserts! (is-authorized-carrier tx-sender shipment-id) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq (get status shipment) STATUS_DELIVERED)) ERR_DELIVERY_CONFIRMED)
        (map-set shipments
            { shipment-id: shipment-id }
            (merge shipment { 
                status: STATUS_DELIVERED,
                delivered-at: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Cancel shipment (sender only)
(define-public (cancel-shipment (shipment-id uint))
    (let ((shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get sender shipment)) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq (get status shipment) STATUS_DELIVERED)) ERR_DELIVERY_CONFIRMED)
        (map-set shipments
            { shipment-id: shipment-id }
            (merge shipment { status: STATUS_CANCELLED })
        )
        (ok true)
    )
)

;; Read-only functions

;; Get shipment details
(define-read-only (get-shipment (shipment-id uint))
    (map-get? shipments { shipment-id: shipment-id })
)

;; Get shipment status
(define-read-only (get-shipment-status (shipment-id uint))
    (match (map-get? shipments { shipment-id: shipment-id })
        shipment (ok (get status shipment))
        ERR_SHIPMENT_NOT_FOUND
    )
)

;; Check if delivery is confirmed
(define-read-only (is-delivered (shipment-id uint))
    (match (map-get? shipments { shipment-id: shipment-id })
        shipment (ok (is-eq (get status shipment) STATUS_DELIVERED))
        ERR_SHIPMENT_NOT_FOUND
    )
)

;; Get next shipment ID
(define-read-only (get-next-shipment-id)
    (var-get next-shipment-id)
)

;; Private functions

;; Check if principal is authorized carrier for shipment
(define-private (is-authorized-carrier (carrier principal) (shipment-id uint))
    (default-to false 
        (get authorized 
            (map-get? carrier-authorizations { carrier: carrier, shipment-id: shipment-id })
        )
    )
)

;; Validate status value
(define-private (is-valid-status (status uint))
    (or (is-eq status STATUS_CREATED)
        (or (is-eq status STATUS_IN_TRANSIT)
            (or (is-eq status STATUS_DELIVERED)
                (is-eq status STATUS_CANCELLED)
            )
        )
    )
)

