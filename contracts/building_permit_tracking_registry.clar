;; title: building_permit_tracking_registry
;; version: 1.0.0
;; summary: Smart contract for Building Permit Tracking Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-PERMIT-EXISTS u409)

(define-data-var permit-counter uint u0)
(define-data-var total-permits uint u0)

(define-map permits
  { permit-id: uint }
  {
    property-address: (string-ascii 100),
    applicant: principal,
    status: (string-ascii 20),
    permit-type: (string-ascii 30),
    created-at: uint,
    expires-at: uint,
    inspections-completed: uint
  }
)

(define-map permit-inspections
  { permit-id: uint, inspection-id: uint }
  {
    inspection-date: uint,
    inspector: principal,
    passed: bool,
    notes: (string-ascii 200)
  }
)

(define-map inspection-counters
  { permit-id: uint }
  { count: uint }
)

(define-public (submit-permit (property-addr (string-ascii 100)) (perm-type (string-ascii 30)))
  (let
    (
      (new-permit-id (+ (var-get permit-counter) u1))
      (expiry-block (+ burn-block-height u52560))
    )
    (map-set permits
      { permit-id: new-permit-id }
      {
        property-address: property-addr,
        applicant: tx-sender,
        status: "submitted",
        permit-type: perm-type,
        created-at: burn-block-height,
        expires-at: expiry-block,
        inspections-completed: u0
      }
    )
    (map-set inspection-counters { permit-id: new-permit-id } { count: u0 })
    (var-set permit-counter new-permit-id)
    (var-set total-permits (+ (var-get total-permits) u1))
    (ok new-permit-id)
  )
)

(define-public (update-permit-status (permit-id uint) (new-status (string-ascii 20)))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender CONTRACT-OWNER))
        (err ERR-UNAUTHORIZED)
        (let ((existing (unwrap! permit (err ERR-NOT-FOUND))))
          (map-set permits
            { permit-id: permit-id }
            (merge existing { status: new-status })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (record-inspection (permit-id uint) (inspector principal) (passed bool) (notes (string-ascii 200)))
  (let
    (
      (permit (map-get? permits { permit-id: permit-id }))
      (counter (map-get? inspection-counters { permit-id: permit-id }))
      (inspection-id (+ (get count (unwrap! counter (err ERR-NOT-FOUND))) u1))
    )
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (begin
        (map-set permit-inspections
          { permit-id: permit-id, inspection-id: inspection-id }
          {
            inspection-date: burn-block-height,
            inspector: inspector,
            passed: passed,
            notes: notes
          }
        )
        (map-set inspection-counters { permit-id: permit-id } { count: inspection-id })
        (let ((existing (unwrap! permit (err ERR-NOT-FOUND))))
          (map-set permits
            { permit-id: permit-id }
            (merge existing { inspections-completed: inspection-id })
          )
        )
        (ok inspection-id)
      )
    )
  )
)

(define-public (revoke-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender CONTRACT-OWNER))
        (err ERR-UNAUTHORIZED)
        (let ((existing (unwrap! permit (err ERR-NOT-FOUND))))
          (map-set permits
            { permit-id: permit-id }
            (merge existing { status: "revoked" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-inspection (permit-id uint) (inspection-id uint))
  (map-get? permit-inspections { permit-id: permit-id, inspection-id: inspection-id })
)

(define-read-only (get-total-permits)
  (ok (var-get total-permits))
)
