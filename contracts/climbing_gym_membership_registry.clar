;; title: climbing_gym_membership_registry
;; version: 1.0.0
;; summary: Smart contract for Climbing Gym Membership Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-TIER u422)
(define-constant ERR-EXPIRED u410)

(define-constant TIER-BASIC u1)
(define-constant TIER-PREMIUM u2)
(define-constant TIER-VIP u3)

(define-constant DURATION-BASIC u30)
(define-constant DURATION-PREMIUM u90)
(define-constant DURATION-VIP u180)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-members uint u0)

(define-map members
  { member-id: principal }
  { 
    name: (string-ascii 50),
    tier: uint,
    created-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map member-checkins
  { member-id: principal }
  { last-checkin: uint, total-visits: uint }
)

(define-map tier-pricing
  { tier: uint }
  { price-in-stx: uint }
)

(define-read-only (get-member (member-id principal))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-member-checkins (member-id principal))
  (map-get? member-checkins { member-id: member-id })
)

(define-read-only (is-member-active (member-id principal))
  (match (map-get? members { member-id: member-id })
    member-record
      (and 
        (get active member-record)
        (< burn-block-height (get expires-at member-record))
      )
    false
  )
)

(define-public (register-member (name (string-ascii 50)) (tier uint))
  (let ((caller tx-sender))
    (match (map-get? members { member-id: caller })
      member-record
        (err ERR-ALREADY-EXISTS)
      (if (or (< tier TIER-BASIC) (> tier TIER-VIP))
        (err ERR-INVALID-TIER)
        (let ((duration (if (is-eq tier TIER-BASIC) 
                           DURATION-BASIC 
                           (if (is-eq tier TIER-PREMIUM) 
                             DURATION-PREMIUM 
                             DURATION-VIP))))
          (map-set members 
            { member-id: caller }
            { 
              name: name,
              tier: tier,
              created-at: burn-block-height,
              expires-at: (+ burn-block-height duration),
              active: true
            }
          )
          (map-set member-checkins
            { member-id: caller }
            { last-checkin: burn-block-height, total-visits: u0 }
          )
          (var-set total-members (+ (var-get total-members) u1))
          (ok true)
        )
      )
    )
  )
)

(define-public (checkin-member (member-id principal))
  (if (is-member-active member-id)
    (match (map-get? member-checkins { member-id: member-id })
      checkin-record
        (begin
          (map-set member-checkins
            { member-id: member-id }
            { 
              last-checkin: burn-block-height,
              total-visits: (+ (get total-visits checkin-record) u1)
            }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-EXPIRED)
  )
)

(define-public (renew-membership (tier uint))
  (let ((caller tx-sender))
    (match (map-get? members { member-id: caller })
      member-record
        (if (or (< tier TIER-BASIC) (> tier TIER-VIP))
          (err ERR-INVALID-TIER)
          (let ((duration (if (is-eq tier TIER-BASIC) 
                             DURATION-BASIC 
                             (if (is-eq tier TIER-PREMIUM) 
                               DURATION-PREMIUM 
                               DURATION-VIP))))
            (map-set members
              { member-id: caller }
              { 
                name: (get name member-record),
                tier: tier,
                created-at: burn-block-height,
                expires-at: (+ burn-block-height duration),
                active: true
              }
            )
            (ok true)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-member (member-id principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? members { member-id: member-id })
      member-record
        (begin
          (map-set members
            { member-id: member-id }
            { 
              name: (get name member-record),
              tier: (get tier member-record),
              created-at: (get created-at member-record),
              expires-at: (get expires-at member-record),
              active: false
            }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)
