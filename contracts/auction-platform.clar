;; Livestock Auction Platform
;; Sales system for animal consignment, bidding, payments, and transportation coordination

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-bid (err u103))
(define-constant err-auction-closed (err u104))

(define-map consignments
  { consignment-id: uint }
  {
    consignor: principal,
    animal-type: (string-ascii 30),
    quantity: uint,
    description: (string-utf8 200),
    minimum-bid: uint,
    status: (string-ascii 20),
    consignment-date: uint
  }
)

(define-map auctions
  { auction-id: uint }
  {
    consignment-id: uint,
    current-bid: uint,
    high-bidder: (optional principal),
    auction-start: uint,
    auction-end: uint,
    status: (string-ascii 20)
  }
)

(define-map bids
  { auction-id: uint, bid-id: uint }
  {
    bidder: principal,
    bid-amount: uint,
    bid-time: uint
  }
)

(define-map payments
  { payment-id: uint }
  {
    auction-id: uint,
    buyer: principal,
    amount: uint,
    payment-date: uint,
    status: (string-ascii 20)
  }
)

(define-map transportation
  { transport-id: uint }
  {
    auction-id: uint,
    pickup-location: (string-utf8 150),
    delivery-location: (string-utf8 150),
    scheduled-date: uint,
    carrier: (optional principal),
    status: (string-ascii 20)
  }
)

(define-data-var consignment-nonce uint u0)
(define-data-var auction-nonce uint u0)
(define-data-var bid-nonce uint u0)
(define-data-var payment-nonce uint u0)
(define-data-var transport-nonce uint u0)

(define-read-only (get-consignment (consignment-id uint))
  (map-get? consignments { consignment-id: consignment-id })
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-bid (auction-id uint) (bid-id uint))
  (map-get? bids { auction-id: auction-id, bid-id: bid-id })
)

(define-read-only (get-payment (payment-id uint))
  (map-get? payments { payment-id: payment-id })
)

(define-read-only (get-transport (transport-id uint))
  (map-get? transportation { transport-id: transport-id })
)

(define-public (consign-animals
  (animal-type (string-ascii 30))
  (quantity uint)
  (description (string-utf8 200))
  (minimum-bid uint))
  (let
    ((consignment-id (+ (var-get consignment-nonce) u1)))
    (map-set consignments
      { consignment-id: consignment-id }
      {
        consignor: tx-sender,
        animal-type: animal-type,
        quantity: quantity,
        description: description,
        minimum-bid: minimum-bid,
        status: "pending",
        consignment-date: stacks-block-height
      }
    )
    (var-set consignment-nonce consignment-id)
    (ok consignment-id)
  )
)

(define-public (create-auction
  (consignment-id uint)
  (auction-duration uint))
  (let
    ((auction-id (+ (var-get auction-nonce) u1))
     (consignment (unwrap! (get-consignment consignment-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set auctions
      { auction-id: auction-id }
      {
        consignment-id: consignment-id,
        current-bid: (get minimum-bid consignment),
        high-bidder: none,
        auction-start: stacks-block-height,
        auction-end: (+ stacks-block-height auction-duration),
        status: "active"
      }
    )
    (var-set auction-nonce auction-id)
    (ok auction-id)
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let
    ((auction (unwrap! (get-auction auction-id) err-not-found))
     (bid-id (+ (var-get bid-nonce) u1)))
    (asserts! (is-eq (get status auction) "active") err-auction-closed)
    (asserts! (> bid-amount (get current-bid auction)) err-invalid-bid)
    (map-set bids
      { auction-id: auction-id, bid-id: bid-id }
      {
        bidder: tx-sender,
        bid-amount: bid-amount,
        bid-time: stacks-block-height
      }
    )
    (map-set auctions
      { auction-id: auction-id }
      (merge auction { current-bid: bid-amount, high-bidder: (some tx-sender) })
    )
    (var-set bid-nonce bid-id)
    (ok bid-id)
  )
)

(define-public (close-auction (auction-id uint))
  (let
    ((auction (unwrap! (get-auction auction-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set auctions
      { auction-id: auction-id }
      (merge auction { status: "closed" })
    )
    (ok true)
  )
)

(define-public (process-payment (auction-id uint) (amount uint))
  (let
    ((payment-id (+ (var-get payment-nonce) u1))
     (auction (unwrap! (get-auction auction-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set payments
      { payment-id: payment-id }
      {
        auction-id: auction-id,
        buyer: (unwrap! (get high-bidder auction) err-not-found),
        amount: amount,
        payment-date: stacks-block-height,
        status: "completed"
      }
    )
    (var-set payment-nonce payment-id)
    (ok payment-id)
  )
)

(define-public (arrange-transportation
  (auction-id uint)
  (pickup-location (string-utf8 150))
  (delivery-location (string-utf8 150))
  (scheduled-date uint))
  (let
    ((transport-id (+ (var-get transport-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (get-auction auction-id)) err-not-found)
    (map-set transportation
      { transport-id: transport-id }
      {
        auction-id: auction-id,
        pickup-location: pickup-location,
        delivery-location: delivery-location,
        scheduled-date: scheduled-date,
        carrier: none,
        status: "scheduled"
      }
    )
    (var-set transport-nonce transport-id)
    (ok transport-id)
  )
)

(define-public (assign-carrier (transport-id uint) (carrier principal))
  (let
    ((transport (unwrap! (get-transport transport-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set transportation
      { transport-id: transport-id }
      (merge transport { carrier: (some carrier), status: "assigned" })
    )
    (ok true)
  )
)

