;; title: mobile_food_vendor_registry
;; version: 1.0.0
;; summary: Smart contract for Mobile Food Vendor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-PERMIT-EXPIRED u403)

(define-constant PERMIT-VALIDITY-BLOCKS u52560)

(define-map vendors
  { vendor-id: principal }
  {
    name: (string-ascii 100),
    food-type: (string-ascii 50),
    location: (string-ascii 150),
    permit-valid-until: uint,
    registration-block: uint,
    active: bool
  }
)

(define-map permits
  { vendor-id: principal }
  {
    issue-date: uint,
    expiration-date: uint,
    status: (string-ascii 20)
  }
)

(define-data-var total-vendors uint u0)

(define-read-only (get-vendor (vendor-id principal))
  (map-get? vendors { vendor-id: vendor-id })
)

(define-read-only (get-permit (vendor-id principal))
  (map-get? permits { vendor-id: vendor-id })
)

(define-read-only (vendor-is-active (vendor-id principal))
  (match (map-get? vendors { vendor-id: vendor-id })
    vendor-data (and (get active vendor-data) (> (get permit-valid-until vendor-data) burn-block-height))
    false
  )
)

(define-public (register-vendor (name (string-ascii 100)) (food-type (string-ascii 50)) (location (string-ascii 150)))
  (let ((vendor-id tx-sender))
    (asserts! (is-none (map-get? vendors { vendor-id: vendor-id })) (err ERR-ALREADY-EXISTS))
    (let ((expiration (+ burn-block-height PERMIT-VALIDITY-BLOCKS)))
      (map-set vendors
        { vendor-id: vendor-id }
        {
          name: name,
          food-type: food-type,
          location: location,
          permit-valid-until: expiration,
          registration-block: burn-block-height,
          active: true
        }
      )
      (map-set permits
        { vendor-id: vendor-id }
        {
          issue-date: burn-block-height,
          expiration-date: expiration,
          status: "active"
        }
      )
      (var-set total-vendors (+ (var-get total-vendors) u1))
      (ok true)
    )
  )
)

(define-public (update-vendor-location (new-location (string-ascii 150)))
  (let ((vendor-id tx-sender))
    (match (map-get? vendors { vendor-id: vendor-id })
      vendor-data
      (begin
        (asserts! (get active vendor-data) (err ERR-UNAUTHORIZED))
        (map-set vendors
          { vendor-id: vendor-id }
          (merge vendor-data { location: new-location })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-permit)
  (let ((vendor-id tx-sender))
    (match (map-get? vendors { vendor-id: vendor-id })
      vendor-data
      (let ((new-expiration (+ burn-block-height PERMIT-VALIDITY-BLOCKS)))
        (map-set vendors
          { vendor-id: vendor-id }
          (merge vendor-data { permit-valid-until: new-expiration })
        )
        (map-set permits
          { vendor-id: vendor-id }
          {
            issue-date: burn-block-height,
            expiration-date: new-expiration,
            status: "active"
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-vendor)
  (let ((vendor-id tx-sender))
    (match (map-get? vendors { vendor-id: vendor-id })
      vendor-data
      (begin
        (map-set vendors
          { vendor-id: vendor-id }
          (merge vendor-data { active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
