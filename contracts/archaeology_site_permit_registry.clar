;; title: archaeology_site_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Archaeology Site Permit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-PERMIT-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-permits uint u0)
(define-data-var next-permit-id uint u1)

(define-map permits
  { permit-id: uint }
  {
    site-name: (string-ascii 100),
    location: (string-ascii 200),
    researcher: principal,
    status: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    artifact-count: uint
  }
)

(define-map site-index
  { site-name: (string-ascii 100) }
  { permit-id: uint }
)

(define-map researcher-permits
  { researcher: principal }
  { permit-ids: (list 50 uint) }
)

(define-public (create-permit (site-name (string-ascii 100)) (location (string-ascii 200)) (duration-blocks uint))
  (let
    (
      (permit-id (var-get next-permit-id))
      (expires-at (+ burn-block-height duration-blocks))
    )
    (asserts! (is-none (map-get? site-index { site-name: site-name })) (err ERR-PERMIT-EXISTS))
    (map-set permits
      { permit-id: permit-id }
      {
        site-name: site-name,
        location: location,
        researcher: tx-sender,
        status: "active",
        created-at: burn-block-height,
        expires-at: expires-at,
        artifact-count: u0
      }
    )
    (map-set site-index { site-name: site-name } { permit-id: permit-id })
    (var-set next-permit-id (+ permit-id u1))
    (var-set total-permits (+ (var-get total-permits) u1))
    (ok permit-id)
  )
)

(define-public (update-artifact-count (permit-id uint) (count uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get researcher (unwrap! permit (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: permit-id }
      (merge (unwrap! permit (err ERR-NOT-FOUND)) { artifact-count: count })
    )
    (ok true)
  )
)

(define-public (revoke-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: permit-id }
      (merge (unwrap! permit (err ERR-NOT-FOUND)) { status: "revoked" })
    )
    (ok true)
  )
)

(define-public (extend-permit (permit-id uint) (additional-blocks uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get researcher (unwrap! permit (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: permit-id }
      (merge (unwrap! permit (err ERR-NOT-FOUND)) { expires-at: (+ (get expires-at (unwrap! permit (err ERR-NOT-FOUND))) additional-blocks) })
    )
    (ok true)
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-site-permit (site-name (string-ascii 100)))
  (match (map-get? site-index { site-name: site-name })
    site-ref (map-get? permits { permit-id: (get permit-id site-ref) })
    none
  )
)

(define-read-only (get-total-permits)
  (ok (var-get total-permits))
)
