;; title: electronic_waste_registry
;; version: 1.0.0
;; summary: Smart contract for Electronic Waste Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-devices uint u0)
(define-data-var total-facilities uint u0)

(define-map devices
  { device-id: uint }
  {
    device-type: (string-ascii 50),
    owner: principal,
    weight-kg: uint,
    registered-at: uint,
    facility-id: uint,
    status: (string-ascii 20)
  }
)

(define-map facilities
  { facility-id: uint }
  {
    facility-name: (string-ascii 100),
    operator: principal,
    location: (string-ascii 100),
    capacity-kg: uint,
    created-at: uint
  }
)

(define-map device-history
  { device-id: uint, timestamp: uint }
  { action: (string-ascii 30), details: (string-ascii 200) }
)

(define-read-only (get-device (device-id uint))
  (map-get? devices { device-id: device-id })
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-device-status (device-id uint))
  (match (map-get? devices { device-id: device-id })
    device (ok (get status device))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-device (device-type (string-ascii 50)) (weight-kg uint) (facility-id uint))
  (let ((device-id (+ (var-get total-devices) u1)))
    (if (is-none (map-get? facilities { facility-id: facility-id }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set devices
          { device-id: device-id }
          {
            device-type: device-type,
            owner: tx-sender,
            weight-kg: weight-kg,
            registered-at: burn-block-height,
            facility-id: facility-id,
            status: "registered"
          }
        )
        (map-set device-history
          { device-id: device-id, timestamp: burn-block-height }
          { action: "registered", details: "Device registered in system" }
        )
        (var-set total-devices device-id)
        (ok device-id)
      )
    )
  )
)

(define-public (register-facility (facility-name (string-ascii 100)) (location (string-ascii 100)) (capacity-kg uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let ((facility-id (+ (var-get total-facilities) u1)))
      (map-set facilities
        { facility-id: facility-id }
        {
          facility-name: facility-name,
          operator: tx-sender,
          location: location,
          capacity-kg: capacity-kg,
          created-at: burn-block-height
        }
      )
      (var-set total-facilities facility-id)
      (ok facility-id)
    )
  )
)

(define-public (update-device-status (device-id uint) (new-status (string-ascii 20)))
  (match (map-get? devices { device-id: device-id })
    device
      (if (is-eq (get owner device) tx-sender)
        (begin
          (map-set devices
            { device-id: device-id }
            (merge device { status: new-status })
          )
          (map-set device-history
            { device-id: device-id, timestamp: burn-block-height }
            { action: "status-updated", details: new-status }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (recycle-device (device-id uint) (facility-id uint))
  (match (map-get? devices { device-id: device-id })
    device
      (if (is-none (map-get? facilities { facility-id: facility-id }))
        (err ERR-NOT-FOUND)
        (begin
          (map-set devices
            { device-id: device-id }
            (merge device { status: "recycled", facility-id: facility-id })
          )
          (map-set device-history
            { device-id: device-id, timestamp: burn-block-height }
            { action: "recycled", details: "Device sent for recycling" }
          )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (retire-device (device-id uint))
  (match (map-get? devices { device-id: device-id })
    device
      (if (is-eq (get owner device) tx-sender)
        (begin
          (map-set devices
            { device-id: device-id }
            (merge device { status: "retired" })
          )
          (map-set device-history
            { device-id: device-id, timestamp: burn-block-height }
            { action: "retired", details: "Device retired from service" }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
