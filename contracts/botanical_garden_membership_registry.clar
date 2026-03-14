;; title: botanical_garden_membership_registry
;; version: 1.0.0
;; summary: Smart contract for Botanical Garden Membership Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-members uint u0)
(define-data-var membership-fee uint u50000)

(define-map members
  { member-id: principal }
  {
    name: (string-ascii 50),
    status: (string-ascii 10),
    join-date: uint,
    membership-tier: (string-ascii 20),
    visit-count: uint
  }
)

(define-map membership-metadata
  { member-id: principal }
  {
    last-visit: uint,
    renewal-date: uint,
    phone: (string-ascii 20)
  }
)

(define-read-only (get-member-info (member-id principal))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-member-metadata (member-id principal))
  (map-get? membership-metadata { member-id: member-id })
)

(define-read-only (get-total-members)
  (ok (var-get total-members))
)

(define-public (register-member (name (string-ascii 50)) (tier (string-ascii 20)))
  (let
    (
      (caller tx-sender)
      (existing (map-get? members { member-id: caller }))
    )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set members
          { member-id: caller }
          {
            name: name,
            status: "active",
            join-date: burn-block-height,
            membership-tier: tier,
            visit-count: u0
          }
        )
        (map-set membership-metadata
          { member-id: caller }
          {
            last-visit: burn-block-height,
            renewal-date: (+ burn-block-height u52560),
            phone: ""
          }
        )
        (var-set total-members (+ (var-get total-members) u1))
        (ok true)
      )
    )
  )
)

(define-public (record-visit (member-id principal))
  (let
    (
      (member (map-get? members { member-id: member-id }))
    )
    (if (is-none member)
      (err ERR-NOT-FOUND)
      (let
        (
          (current-member (unwrap-panic member))
          (new-visit-count (+ (get visit-count current-member) u1))
        )
        (map-set members
          { member-id: member-id }
          (merge current-member { visit-count: new-visit-count })
        )
        (map-set membership-metadata
          { member-id: member-id }
          {
            last-visit: burn-block-height,
            renewal-date: (get renewal-date (unwrap-panic (map-get? membership-metadata { member-id: member-id }))),
            phone: (get phone (unwrap-panic (map-get? membership-metadata { member-id: member-id })))
          }
        )
        (ok new-visit-count)
      )
    )
  )
)

(define-public (update-membership-status (member-id principal) (new-status (string-ascii 10)))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let
      (
        (member (map-get? members { member-id: member-id }))
      )
      (if (is-none member)
        (err ERR-NOT-FOUND)
        (begin
          (map-set members
            { member-id: member-id }
            (merge (unwrap-panic member) { status: new-status })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (renew-membership (member-id principal))
  (let
    (
      (member (map-get? members { member-id: member-id }))
      (metadata (map-get? membership-metadata { member-id: member-id }))
    )
    (if (or (is-none member) (is-none metadata))
      (err ERR-NOT-FOUND)
      (begin
        (map-set membership-metadata
          { member-id: member-id }
          {
            last-visit: (get last-visit (unwrap-panic metadata)),
            renewal-date: (+ burn-block-height u52560),
            phone: (get phone (unwrap-panic metadata))
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (update-contact-info (phone (string-ascii 20)))
  (let
    (
      (metadata (map-get? membership-metadata { member-id: tx-sender }))
    )
    (if (is-none metadata)
      (err ERR-NOT-FOUND)
      (begin
        (map-set membership-metadata
          { member-id: tx-sender }
          {
            last-visit: (get last-visit (unwrap-panic metadata)),
            renewal-date: (get renewal-date (unwrap-panic metadata)),
            phone: phone
          }
        )
        (ok true)
      )
    )
  )
)
