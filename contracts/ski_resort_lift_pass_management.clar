;; title: ski_resort_lift_pass_management
;; version: 1.0.0
;; summary: Smart contract for Ski Resort Lift Pass Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-PASS-TYPE (err u402))
(define-constant ERR-PASS-EXPIRED (err u403))
(define-constant ERR-INSUFFICIENT-BALANCE (err u405))
(define-constant ERR-INVALID-DURATION (err u406))
(define-constant ERR-PASS-ALREADY-ACTIVE (err u407))

(define-data-var next-pass-id uint u0)
(define-data-var resort-name (string-ascii 256) "Alpine Peak Resort")
(define-data-var daily-pass-price uint u10000000)
(define-data-var season-pass-price uint u500000000)

(define-map pass-holders
  { pass-id: uint }
  {
    owner: principal,
    pass-type: (string-ascii 20),
    purchase-block: uint,
    expiration-block: uint,
    lift-access-count: uint,
    is-active: bool
  }
)

(define-map user-passes
  { user: principal }
  { pass-ids: (list 100 uint) }
)

(define-map pass-types
  { type-name: (string-ascii 20) }
  {
    duration-blocks: uint,
    price: uint,
    daily-lift-limit: uint,
    description: (string-ascii 256)
  }
)

(define-map daily-usage
  { pass-id: uint, day-block: uint }
  { lift-count: uint }
)

(define-map resort-balance
  { user: principal }
  { balance: uint }
)

(define-read-only (get-pass-info (pass-id uint))
  (map-get? pass-holders { pass-id: pass-id })
)

(define-read-only (get-user-passes (user principal))
  (map-get? user-passes { user: user })
)

(define-read-only (is-pass-valid (pass-id uint))
  (let ((pass (map-get? pass-holders { pass-id: pass-id })))
    (if (is-some pass)
      (let ((pass-data (unwrap-panic pass)))
        (and
          (get is-active pass-data)
          (<= burn-block-height (get expiration-block pass-data))
        )
      )
      false
    )
  )
)

(define-read-only (get-pass-type-info (type-name (string-ascii 20)))
  (map-get? pass-types { type-name: type-name })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? resort-balance { user: user })))
)

(define-read-only (get-daily-usage (pass-id uint) (day-block uint))
  (default-to u0 (get lift-count (map-get? daily-usage { pass-id: pass-id, day-block: day-block })))
)

(define-public (register-pass-type
  (type-name (string-ascii 20))
  (duration-blocks uint)
  (price uint)
  (daily-limit uint)
  (description (string-ascii 256))
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> duration-blocks u0) ERR-INVALID-DURATION)
    (map-set pass-types
      { type-name: type-name }
      {
        duration-blocks: duration-blocks,
        price: price,
        daily-lift-limit: daily-limit,
        description: description
      }
    )
    (ok type-name)
  )
)

(define-public (purchase-lift-pass (pass-type (string-ascii 20)))
  (let (
    (type-info (unwrap! (map-get? pass-types { type-name: pass-type }) ERR-INVALID-PASS-TYPE))
    (new-pass-id (var-get next-pass-id))
    (pass-price (get price type-info))
    (user-balance (get-user-balance tx-sender))
  )
    (asserts! (>= user-balance pass-price) ERR-INSUFFICIENT-BALANCE)
    (map-set pass-holders
      { pass-id: new-pass-id }
      {
        owner: tx-sender,
        pass-type: pass-type,
        purchase-block: burn-block-height,
        expiration-block: (+ burn-block-height (get duration-blocks type-info)),
        lift-access-count: u0,
        is-active: true
      }
    )
    (map-set resort-balance
      { user: tx-sender }
      { balance: (- user-balance pass-price) }
    )
    (let ((user-pass-list (default-to (list) (get pass-ids (map-get? user-passes { user: tx-sender })))))
      (map-set user-passes
        { user: tx-sender }
        { pass-ids: (unwrap! (as-max-len? (append user-pass-list new-pass-id) u100) ERR-INSUFFICIENT-BALANCE) }
      )
    )
    (var-set next-pass-id (+ new-pass-id u1))
    (ok new-pass-id)
  )
)

(define-public (use-lift-access (pass-id uint))
  (let (
    (pass (unwrap! (map-get? pass-holders { pass-id: pass-id }) ERR-NOT-FOUND))
    (type-info (unwrap! (map-get? pass-types { type-name: (get pass-type pass) }) ERR-INVALID-PASS-TYPE))
    (current-day (/ burn-block-height u144))
    (daily-count (get-daily-usage pass-id current-day))
    (daily-limit (get daily-lift-limit type-info))
  )
    (asserts! (is-eq tx-sender (get owner pass)) ERR-UNAUTHORIZED)
    (asserts! (get is-active pass) ERR-PASS-EXPIRED)
    (asserts! (<= burn-block-height (get expiration-block pass)) ERR-PASS-EXPIRED)
    (asserts! (< daily-count daily-limit) ERR-PASS-EXPIRED)
    (map-set daily-usage
      { pass-id: pass-id, day-block: current-day }
      { lift-count: (+ daily-count u1) }
    )
    (map-set pass-holders
      { pass-id: pass-id }
      (merge pass { lift-access-count: (+ (get lift-access-count pass) u1) })
    )
    (ok (+ daily-count u1))
  )
)

(define-public (deactivate-pass (pass-id uint))
  (let ((pass (unwrap! (map-get? pass-holders { pass-id: pass-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner pass)) ERR-UNAUTHORIZED)
    (map-set pass-holders
      { pass-id: pass-id }
      (merge pass { is-active: false })
    )
    (ok true)
  )
)

(define-public (add-resort-balance (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INSUFFICIENT-BALANCE)
    (let ((current-balance (get-user-balance tx-sender)))
      (map-set resort-balance
        { user: tx-sender }
        { balance: (+ current-balance amount) }
      )
      (ok true)
    )
  )
)
