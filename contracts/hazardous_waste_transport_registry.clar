;; title: hazardous_waste_transport_registry
;; version: 1.0.0
;; summary: Smart contract for Hazardous Waste Transport Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map shipments
  { shipment-id: uint }
  { 
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    material-type: (string-ascii 50),
    quantity: uint,
    status: (string-ascii 20),
    carrier: principal,
    created-at: uint,
    updated-at: uint
  }
)

(define-map carriers
  { carrier-address: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    is-approved: bool,
    registration-block: uint
  }
)

(define-data-var next-shipment-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-carrier (name (string-ascii 100)) (license (string-ascii 50)))
  (let ((caller tx-sender))
    (if (is-some (map-get? carriers { carrier-address: caller }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set carriers 
          { carrier-address: caller }
          { name: name, license-number: license, is-approved: false, registration-block: burn-block-height }
        )
        (ok true)
      )
    )
  )
)

(define-public (approve-carrier (carrier principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((carrier-data (map-get? carriers { carrier-address: carrier })))
      (if (is-none carrier-data)
        (err ERR-NOT-FOUND)
        (begin
          (map-set carriers
            { carrier-address: carrier }
            (merge (unwrap-panic carrier-data) { is-approved: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (create-shipment 
  (origin (string-ascii 100))
  (destination (string-ascii 100))
  (material (string-ascii 50))
  (qty uint))
  (let ((caller tx-sender) (shipment-id (var-get next-shipment-id)))
    (let ((carrier-info (map-get? carriers { carrier-address: caller })))
      (if (is-none carrier-info)
        (err ERR-UNAUTHORIZED)
        (if (not (get is-approved (unwrap-panic carrier-info)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set shipments
              { shipment-id: shipment-id }
              {
                origin: origin,
                destination: destination,
                material-type: material,
                quantity: qty,
                status: "pending",
                carrier: caller,
                created-at: burn-block-height,
                updated-at: burn-block-height
              }
            )
            (var-set next-shipment-id (+ shipment-id u1))
            (ok shipment-id)
          )
        )
      )
    )
  )
)

(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)))
  (let ((shipment (map-get? shipments { shipment-id: shipment-id })))
    (if (is-none shipment)
      (err ERR-NOT-FOUND)
      (let ((current-shipment (unwrap-panic shipment)))
        (if (not (is-eq tx-sender (get carrier current-shipment)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set shipments
              { shipment-id: shipment-id }
              (merge current-shipment { status: new-status, updated-at: burn-block-height })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-carrier-info (carrier principal))
  (map-get? carriers { carrier-address: carrier })
)

(define-read-only (get-next-shipment-id)
  (var-get next-shipment-id)
)
