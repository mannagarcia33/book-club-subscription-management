;; title: book_club_subscription_management
;; version: 1.0.0
;; summary: Smart contract for Book Club Subscription Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-MEMBER u409)
(define-constant ERR-EXPIRED u410)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-club-id uint u1)

(define-map members 
  { club-id: uint, member: principal }
  { subscription-tier: (string-ascii 10), join-height: uint, expiration-height: uint, paid-amount: uint }
)

(define-map clubs
  { club-id: uint }
  { name: (string-ascii 50), owner: principal, monthly-fee: uint, total-members: uint }
)

(define-map book-selections
  { club-id: uint, month: uint }
  { book-title: (string-ascii 100), author: (string-ascii 50), selected-height: uint }
)

(define-read-only (get-club-info (club-id uint))
  (map-get? clubs { club-id: club-id })
)

(define-read-only (get-member-subscription (club-id uint) (member principal))
  (map-get? members { club-id: club-id, member: member })
)

(define-read-only (is-member-active (club-id uint) (member principal))
  (match (map-get? members { club-id: club-id, member: member })
    subscription (>= (get expiration-height subscription) burn-block-height)
    false
  )
)

(define-public (create-club (name (string-ascii 50)) (monthly-fee uint))
  (let ((new-id (var-get next-club-id)))
    (if (> monthly-fee u0)
      (begin
        (map-set clubs
          { club-id: new-id }
          { name: name, owner: tx-sender, monthly-fee: monthly-fee, total-members: u0 }
        )
        (var-set next-club-id (+ new-id u1))
        (ok new-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (subscribe-to-club (club-id uint) (tier (string-ascii 10)))
  (match (map-get? clubs { club-id: club-id })
    club
    (if (is-some (map-get? members { club-id: club-id, member: tx-sender }))
      (err ERR-ALREADY-MEMBER)
      (begin
        (map-set members
          { club-id: club-id, member: tx-sender }
          { subscription-tier: tier, join-height: burn-block-height, expiration-height: (+ burn-block-height u26280), paid-amount: (get monthly-fee club) }
        )
        (map-set clubs
          { club-id: club-id }
          (merge club { total-members: (+ (get total-members club) u1) })
        )
        (ok true)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (renew-subscription (club-id uint))
  (match (map-get? members { club-id: club-id, member: tx-sender })
    subscription
    (begin
      (map-set members
        { club-id: club-id, member: tx-sender }
        (merge subscription { expiration-height: (+ burn-block-height u26280), paid-amount: (+ (get paid-amount subscription) (get monthly-fee (unwrap! (map-get? clubs { club-id: club-id }) (err ERR-NOT-FOUND)))) })
      )
      (ok true)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (select-book (club-id uint) (month uint) (book-title (string-ascii 100)) (author (string-ascii 50)))
  (let ((club (map-get? clubs { club-id: club-id })))
    (if (is-some club)
      (if (is-eq tx-sender (get owner (unwrap! club (err ERR-NOT-FOUND))))
        (begin
          (map-set book-selections
            { club-id: club-id, month: month }
            { book-title: book-title, author: author, selected-height: burn-block-height }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-subscription (club-id uint))
  (match (map-get? members { club-id: club-id, member: tx-sender })
    subscription
    (begin
      (map-delete members { club-id: club-id, member: tx-sender })
      (match (map-get? clubs { club-id: club-id })
        club
        (begin
          (map-set clubs
            { club-id: club-id }
            (merge club { total-members: (if (> (get total-members club) u0) (- (get total-members club) u1) u0) })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-NOT-FOUND)
  )
)
