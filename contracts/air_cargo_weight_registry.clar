;; title: air_cargo_weight_registry
;; version: 1.0.0
;; summary: Smart contract for Air Cargo Weight Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-WEIGHT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXCEEDED-CAPACITY u413)

(define-constant MAX-CARGO-WEIGHT u100000)
(define-constant AIRCRAFT-CAPACITY u50000)

(define-map cargo-shipments
  { shipment-id: (string-ascii 20) }
  {
    origin: (string-ascii 50),
    destination: (string-ascii 50),
    weight-kg: uint,
    registered-by: principal,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map aircraft-loads
  { aircraft-code: (string-ascii 10) }
  {
    total-weight: uint,
    shipment-count: uint,
    last-updated: uint
  }
)

(define-map weight-history
  { shipment-id: (string-ascii 20) }
  {
    original-weight: uint,
    current-weight: uint,
    verification-count: uint
  }
)

(define-data-var registry-operator principal tx-sender)
(define-data-var total-registered-weight uint u0)

(define-public (register-shipment (shipment-id (string-ascii 20)) (origin (string-ascii 50)) (destination (string-ascii 50)) (weight-kg uint))
  (begin
    (asserts! (> weight-kg u0) (err ERR-INVALID-WEIGHT))
    (asserts! (<= weight-kg MAX-CARGO-WEIGHT) (err ERR-EXCEEDED-CAPACITY))
    (asserts! (is-none (map-get? cargo-shipments { shipment-id: shipment-id })) (err ERR-ALREADY-EXISTS))
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      {
        origin: origin,
        destination: destination,
        weight-kg: weight-kg,
        registered-by: tx-sender,
        created-at: burn-block-height,
        status: "registered"
      }
    )
    (map-set weight-history
      { shipment-id: shipment-id }
      {
        original-weight: weight-kg,
        current-weight: weight-kg,
        verification-count: u0
      }
    )
    (var-set total-registered-weight (+ (var-get total-registered-weight) weight-kg))
    (ok shipment-id)
  )
)

(define-public (load-to-aircraft (shipment-id (string-ascii 20)) (aircraft-code (string-ascii 10)))
  (let ((shipment (unwrap! (map-get? cargo-shipments { shipment-id: shipment-id }) (err ERR-NOT-FOUND)))
        (weight (get weight-kg shipment))
        (current-load (default-to { total-weight: u0, shipment-count: u0, last-updated: u0 } (map-get? aircraft-loads { aircraft-code: aircraft-code })))
        (new-total (+ (get total-weight current-load) weight)))
    (asserts! (<= new-total AIRCRAFT-CAPACITY) (err ERR-EXCEEDED-CAPACITY))
    (map-set aircraft-loads
      { aircraft-code: aircraft-code }
      {
        total-weight: new-total,
        shipment-count: (+ (get shipment-count current-load) u1),
        last-updated: burn-block-height
      }
    )
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      (merge shipment { status: "loaded" })
    )
    (ok new-total)
  )
)

(define-public (verify-weight (shipment-id (string-ascii 20)) (verified-weight-kg uint))
  (let ((history (unwrap! (map-get? weight-history { shipment-id: shipment-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq tx-sender (var-get registry-operator)) (err ERR-UNAUTHORIZED))
    (map-set weight-history
      { shipment-id: shipment-id }
      {
        original-weight: (get original-weight history),
        current-weight: verified-weight-kg,
        verification-count: (+ (get verification-count history) u1)
      }
    )
    (ok verified-weight-kg)
  )
)

(define-public (mark-delivered (shipment-id (string-ascii 20)))
  (let ((shipment (unwrap! (map-get? cargo-shipments { shipment-id: shipment-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq (get status shipment) "loaded") (err ERR-UNAUTHORIZED))
    (map-set cargo-shipments
      { shipment-id: shipment-id }
      (merge shipment { status: "delivered" })
    )
    (ok true)
  )
)

(define-read-only (get-shipment-info (shipment-id (string-ascii 20)))
  (map-get? cargo-shipments { shipment-id: shipment-id })
)

(define-read-only (get-aircraft-load (aircraft-code (string-ascii 10)))
  (map-get? aircraft-loads { aircraft-code: aircraft-code })
)

(define-read-only (get-weight-history (shipment-id (string-ascii 20)))
  (map-get? weight-history { shipment-id: shipment-id })
)
