;; title: event_ticket_sales_platform
;; version: 1.0.0
;; summary: Smart contract for Event Ticket Sales Platform

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-EVENT-NOT-FOUND (err u405))
(define-constant ERR-INSUFFICIENT-TICKETS (err u406))
(define-constant ERR-EVENT-CANCELLED (err u407))
(define-constant ERR-INVALID-PRICE (err u408))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-data-var platform-fee-percent uint u5)
(define-data-var total-events uint u0)
(define-data-var total-tickets-sold uint u0)
(define-data-var platform-balance uint u0)

(define-map events
  { event-id: uint }
  {
    organizer: principal,
    name: (string-ascii 256),
    description: (string-ascii 1024),
    venue: (string-ascii 256),
    total-tickets: uint,
    tickets-sold: uint,
    price-per-ticket: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool,
    created-block: uint
  }
)

(define-map tickets-owned
  { event-id: uint, buyer: principal }
  { quantity: uint, purchase-block: uint }
)

(define-map event-revenue
  { event-id: uint }
  { total-revenue: uint, organizer-balance: uint }
)

(define-map platform-users
  { user: principal }
  { total-purchases: uint, total-spent: uint, is-verified: bool }
)

(define-public (create-event
  (event-name (string-ascii 256))
  (description (string-ascii 1024))
  (venue (string-ascii 256))
  (total-tickets uint)
  (price-per-ticket uint)
  (event-start-block uint)
  (event-end-block uint)
)
  (let ((new-event-id (+ (var-get total-events) u1)))
    (asserts! (> total-tickets u0) ERR-INVALID-AMOUNT)
    (asserts! (> price-per-ticket u0) ERR-INVALID-PRICE)
    (asserts! (> event-end-block event-start-block) ERR-INVALID-AMOUNT)
    (asserts! (> event-start-block burn-block-height) ERR-INVALID-AMOUNT)
    
    (map-set events
      { event-id: new-event-id }
      {
        organizer: tx-sender,
        name: event-name,
        description: description,
        venue: venue,
        total-tickets: total-tickets,
        tickets-sold: u0,
        price-per-ticket: price-per-ticket,
        start-block: event-start-block,
        end-block: event-end-block,
        is-active: true,
        created-block: burn-block-height
      }
    )
    
    (map-set event-revenue
      { event-id: new-event-id }
      { total-revenue: u0, organizer-balance: u0 }
    )
    
    (var-set total-events new-event-id)
    (ok new-event-id)
  )
)

(define-public (purchase-tickets
  (event-id uint)
  (quantity uint)
)
  (let (
    (event (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND))
    (current-revenue (unwrap! (map-get? event-revenue { event-id: event-id }) ERR-NOT-FOUND))
    (user-data (default-to { total-purchases: u0, total-spent: u0, is-verified: false } (map-get? platform-users { user: tx-sender })))
    (total-cost (* quantity (get price-per-ticket event)))
    (platform-fee (/ (* total-cost (var-get platform-fee-percent)) u100))
    (organizer-payment (- total-cost platform-fee))
  )
    (asserts! (get is-active event) ERR-EVENT-CANCELLED)
    (asserts! (>= burn-block-height (get start-block event)) ERR-INVALID-AMOUNT)
    (asserts! (< burn-block-height (get end-block event)) ERR-INVALID-AMOUNT)
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    (asserts! (<= (+ (get tickets-sold event) quantity) (get total-tickets event)) ERR-INSUFFICIENT-TICKETS)
    
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    
    (let ((current-tickets (default-to { quantity: u0, purchase-block: burn-block-height } (map-get? tickets-owned { event-id: event-id, buyer: tx-sender }))))
      (map-set tickets-owned
        { event-id: event-id, buyer: tx-sender }
        { quantity: (+ (get quantity current-tickets) quantity), purchase-block: burn-block-height }
      )
    )
    
    (map-set events
      { event-id: event-id }
      (merge event { tickets-sold: (+ (get tickets-sold event) quantity) })
    )
    
    (map-set event-revenue
      { event-id: event-id }
      {
        total-revenue: (+ (get total-revenue current-revenue) total-cost),
        organizer-balance: (+ (get organizer-balance current-revenue) organizer-payment)
      }
    )
    
    (map-set platform-users
      { user: tx-sender }
      {
        total-purchases: (+ (get total-purchases user-data) quantity),
        total-spent: (+ (get total-spent user-data) total-cost),
        is-verified: (get is-verified user-data)
      }
    )
    
    (var-set platform-balance (+ (var-get platform-balance) platform-fee))
    (var-set total-tickets-sold (+ (var-get total-tickets-sold) quantity))
    
    (ok { total-cost: total-cost, platform-fee: platform-fee, organizer-payment: organizer-payment })
  )
)

(define-public (cancel-event (event-id uint))
  (let ((event (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer event)) ERR-UNAUTHORIZED)
    (asserts! (get is-active event) ERR-INVALID-AMOUNT)
    
    (map-set events
      { event-id: event-id }
      (merge event { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (claim-organizer-earnings (event-id uint))
  (let (
    (event (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND))
    (revenue (unwrap! (map-get? event-revenue { event-id: event-id }) ERR-NOT-FOUND))
    (earnings (get organizer-balance revenue))
  )
    (asserts! (is-eq tx-sender (get organizer event)) ERR-UNAUTHORIZED)
    (asserts! (> earnings u0) ERR-INVALID-AMOUNT)
    
    (try! (as-contract (stx-transfer? earnings tx-sender (get organizer event))))
    
    (map-set event-revenue
      { event-id: event-id }
      { total-revenue: (get total-revenue revenue), organizer-balance: u0 }
    )

    (ok true)
  )
)
