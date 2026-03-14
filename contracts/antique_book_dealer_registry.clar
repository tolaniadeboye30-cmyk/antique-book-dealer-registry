;; title: antique_book_dealer_registry
;; version: 1.0.0
;; summary: Smart contract for Antique Book Dealer Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-dealer-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map dealers
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    specialization: (string-ascii 50),
    verified: bool,
    reputation-score: uint,
    created-at: uint,
    book-count: uint
  }
)

(define-map dealer-by-owner
  { owner: principal }
  { id: uint }
)

(define-map books
  { id: uint }
  {
    dealer-id: uint,
    title: (string-ascii 150),
    author: (string-ascii 100),
    year-published: uint,
    condition: (string-ascii 20),
    price: uint,
    listed-at: uint
  }
)

(define-data-var next-book-id uint u0)

(define-public (register-dealer (name (string-ascii 100)) (specialization (string-ascii 50)))
  (let
    (
      (dealer-id (var-get next-dealer-id))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? dealer-by-owner { owner: caller })) (err ERR-ALREADY-REGISTERED))
    (map-set dealers
      { id: dealer-id }
      {
        owner: caller,
        name: name,
        specialization: specialization,
        verified: false,
        reputation-score: u0,
        created-at: burn-block-height,
        book-count: u0
      }
    )
    (map-set dealer-by-owner { owner: caller } { id: dealer-id })
    (var-set next-dealer-id (+ dealer-id u1))
    (ok dealer-id)
  )
)

(define-public (verify-dealer (dealer-id uint))
  (let
    (
      (dealer (map-get? dealers { id: dealer-id }))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some dealer) (err ERR-NOT-FOUND))
    (map-set dealers
      { id: dealer-id }
      (merge (unwrap-panic dealer) { verified: true })
    )
    (ok true)
  )
)

(define-public (list-book (dealer-id uint) (title (string-ascii 150)) (author (string-ascii 100)) (year-published uint) (condition (string-ascii 20)) (price uint))
  (let
    (
      (dealer (map-get? dealers { id: dealer-id }))
      (book-id (var-get next-book-id))
      (caller tx-sender)
    )
    (asserts! (is-some dealer) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic dealer)) caller) (err ERR-UNAUTHORIZED))
    (map-set books
      { id: book-id }
      {
        dealer-id: dealer-id,
        title: title,
        author: author,
        year-published: year-published,
        condition: condition,
        price: price,
        listed-at: burn-block-height
      }
    )
    (map-set dealers
      { id: dealer-id }
      (merge (unwrap-panic dealer) { book-count: (+ (get book-count (unwrap-panic dealer)) u1) })
    )
    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

(define-public (update-reputation (dealer-id uint) (score-change int))
  (let
    (
      (dealer (map-get? dealers { id: dealer-id }))
      (current-score (get reputation-score (unwrap-panic dealer)))
      (new-score (if (>= score-change 0) (+ current-score (to-uint score-change)) (- current-score (to-uint (* score-change -1)))))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some dealer) (err ERR-NOT-FOUND))
    (map-set dealers
      { id: dealer-id }
      (merge (unwrap-panic dealer) { reputation-score: new-score })
    )
    (ok new-score)
  )
)

(define-read-only (get-dealer (dealer-id uint))
  (map-get? dealers { id: dealer-id })
)

(define-read-only (get-dealer-by-owner (owner principal))
  (match (map-get? dealer-by-owner { owner: owner })
    dealer-ref (ok (get id dealer-ref))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-book (book-id uint))
  (map-get? books { id: book-id })
)
