;; title: harbor_cargo_shipping_logistics
;; version: 1.0.0
;; summary: Smart contract for Harbor Cargo Shipping Logistics

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u2))
(define-constant ERR-INVALID-STATUS (err u3))
(define-constant ERR-ALREADY-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-FUNDS (err u5))
(define-constant ERR-INVALID-DESTINATION (err u6))

(define-data-var next-shipment-id uint u0)
(define-data-var total-shipments uint u0)
(define-data-var total-cargo-volume uint u0)

(define-map shipments
  { shipment-id: uint }
  {
    origin-port: (string-ascii 32),
    destination-port: (string-ascii 32),
    cargo-description: (string-ascii 256),
    cargo-weight: uint,
    cargo-value: uint,
    status: (string-ascii 16),
    shipper: principal,
    carrier: principal,
    created-block: uint,
    estimated-delivery-block: uint,
    actual-delivery-block: (optional uint)
  }
)

(define-map cargo-tracking
  { tracking-id: (string-ascii 32) }
  {
    shipment-id: uint,
    last-update-block: uint,
    last-location: (string-ascii 64),
    temperature: (optional int),
    humidity: (optional int)
  }
)

(define-map port-inventory
  { port-name: (string-ascii 32) }
  {
    total-capacity: uint,
    current-volume: uint,
    active-shipments: uint
  }
)

(define-map carrier-ratings
  { carrier: principal }
  {
    total-shipments: uint,
    successful-deliveries: uint,
    average-rating: uint,
    total-revenue: uint
  }
)

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-shipment-status (shipment-id uint))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment (ok (get status shipment))
    (err ERR-SHIPMENT-NOT-FOUND)
  )
)

(define-read-only (get-cargo-tracking (tracking-id (string-ascii 32)))
  (map-get? cargo-tracking { tracking-id: tracking-id })
)

(define-read-only (get-port-inventory (port-name (string-ascii 32)))
  (map-get? port-inventory { port-name: port-name })
)

(define-read-only (get-carrier-rating (carrier principal))
  (map-get? carrier-ratings { carrier: carrier })
)

(define-read-only (get-next-shipment-id)
  (var-get next-shipment-id)
)

(define-public (register-shipment
  (origin-port (string-ascii 32))
  (destination-port (string-ascii 32))
  (cargo-description (string-ascii 256))
  (cargo-weight uint)
  (cargo-value uint)
  (estimated-days uint)
)
  (let (
    (shipment-id (var-get next-shipment-id))
    (delivery-block (+ burn-block-height (* estimated-days u144)))
  )
    (asserts! (> cargo-weight u0) (err ERR-INVALID-DESTINATION))
    (asserts! (> estimated-days u0) (err ERR-INVALID-DESTINATION))
    (map-insert shipments
      { shipment-id: shipment-id }
      {
        origin-port: origin-port,
        destination-port: destination-port,
        cargo-description: cargo-description,
        cargo-weight: cargo-weight,
        cargo-value: cargo-value,
        status: "registered",
        shipper: tx-sender,
        carrier: tx-sender,
        created-block: burn-block-height,
        estimated-delivery-block: delivery-block,
        actual-delivery-block: none
      }
    )
    (var-set next-shipment-id (+ shipment-id u1))
    (var-set total-shipments (+ (var-get total-shipments) u1))
    (var-set total-cargo-volume (+ (var-get total-cargo-volume) cargo-weight))
    (ok shipment-id)
  )
)

(define-public (assign-carrier (shipment-id uint) (carrier principal))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) (err ERR-SHIPMENT-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get shipper shipment)) (err ERR-UNAUTHORIZED))
    (asserts! (is-eq (get status shipment) "registered") (err ERR-INVALID-STATUS))
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { carrier: carrier, status: "in-transit" })
    )
    (ok true)
  )
)

(define-public (update-cargo-location
  (tracking-id (string-ascii 32))
  (shipment-id uint)
  (location (string-ascii 64))
  (temperature (optional int))
  (humidity (optional int))
)
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) (err ERR-SHIPMENT-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get carrier shipment)) (err ERR-UNAUTHORIZED))
    (asserts! (or (is-eq (get status shipment) "in-transit") (is-eq (get status shipment) "at-port")) (err ERR-INVALID-STATUS))
    (map-set cargo-tracking
      { tracking-id: tracking-id }
      {
        shipment-id: shipment-id,
        last-update-block: burn-block-height,
        last-location: location,
        temperature: temperature,
        humidity: humidity
      }
    )
    (ok true)
  )
)

(define-public (mark-delivered (shipment-id uint))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) (err ERR-SHIPMENT-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get carrier shipment)) (err ERR-UNAUTHORIZED))
    (asserts! (is-eq (get status shipment) "in-transit") (err ERR-INVALID-STATUS))
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: "delivered", actual-delivery-block: (some burn-block-height) })
    )
    (ok true)
  )
)

(define-public (rate-carrier (carrier principal) (rating uint))
  (let (
    (current-rating (default-to { total-shipments: u0, successful-deliveries: u0, average-rating: u0, total-revenue: u0 } (map-get? carrier-ratings { carrier: carrier })))
  )
    (asserts! (<= rating u5) (err ERR-INVALID-STATUS))
    (map-set carrier-ratings
      { carrier: carrier }
      {
        total-shipments: (get total-shipments current-rating),
        successful-deliveries: (+ (get successful-deliveries current-rating) u1),
        average-rating: (/ (+ (get average-rating current-rating) rating) u2),
        total-revenue: (get total-revenue current-rating)
      }
    )
    (ok true)
  )
)
