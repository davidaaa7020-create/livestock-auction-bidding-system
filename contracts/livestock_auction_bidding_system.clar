;; title: livestock_auction_bidding_system
;; version: 1.0.0
;; summary: Smart contract for Livestock Auction Bidding System

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-BID (err u400))
(define-constant ERR-AUCTION-CLOSED (err u403))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))
(define-constant ERR-INVALID-AUCTION (err u405))
(define-constant ERR-BID-TOO-LOW (err u406))
(define-constant MIN-BID-INCREMENT u100)
(define-constant AUCTION-DURATION u1000)

(define-map auctions
  { auction-id: uint }
  {
    auctioneer: principal,
    livestock-type: (string-ascii 50),
    starting-price: uint,
    current-bid: uint,
    highest-bidder: (optional principal),
    start-block: uint,
    end-block: uint,
    is-active: bool,
    description: (string-ascii 256)
  }
)

(define-map bids
  { auction-id: uint, bidder: principal }
  {
    bid-amount: uint,
    bid-block: uint,
    bid-count: uint
  }
)

(define-map user-balance
  { user: principal }
  {
    balance: uint,
    locked-amount: uint
  }
)

(define-data-var auction-counter uint u0)
(define-data-var total-auctions-completed uint u0)

(define-public (create-auction (livestock-type (string-ascii 50)) (starting-price uint) (description (string-ascii 256)))
  (let ((auction-id (var-get auction-counter)))
    (if (> starting-price u0)
      (begin
        (map-set auctions
          { auction-id: auction-id }
          {
            auctioneer: tx-sender,
            livestock-type: livestock-type,
            starting-price: starting-price,
            current-bid: starting-price,
            highest-bidder: none,
            start-block: burn-block-height,
            end-block: (+ burn-block-height AUCTION-DURATION),
            is-active: true,
            description: description
          }
        )
        (var-set auction-counter (+ auction-id u1))
        (ok auction-id)
      )
      ERR-INVALID-BID
    )
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let (
    (auction (map-get? auctions { auction-id: auction-id }))
    (current-user-bid (map-get? bids { auction-id: auction-id, bidder: tx-sender }))
  )
    (if (is-some auction)
      (let ((auction-data (unwrap! auction ERR-NOT-FOUND)))
        (if (get is-active auction-data)
          (if (< burn-block-height (get end-block auction-data))
            (if (>= bid-amount (+ (get current-bid auction-data) MIN-BID-INCREMENT))
              (begin
                (match current-user-bid
                  existing-bid
                  (begin
                    (map-set bids
                      { auction-id: auction-id, bidder: tx-sender }
                      {
                        bid-amount: bid-amount,
                        bid-block: burn-block-height,
                        bid-count: (+ (get bid-count existing-bid) u1)
                      }
                    )
                  )
                  (map-set bids
                    { auction-id: auction-id, bidder: tx-sender }
                    {
                      bid-amount: bid-amount,
                      bid-block: burn-block-height,
                      bid-count: u1
                    }
                  )
                )
                (map-set auctions
                  { auction-id: auction-id }
                  (merge auction-data {
                    current-bid: bid-amount,
                    highest-bidder: (some tx-sender)
                  })
                )
                (ok true)
              )
              ERR-BID-TOO-LOW
            )
            ERR-AUCTION-CLOSED
          )
          ERR-AUCTION-CLOSED
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (close-auction (auction-id uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (if (is-some auction)
      (let ((auction-data (unwrap! auction ERR-NOT-FOUND)))
        (if (is-eq (get auctioneer auction-data) tx-sender)
          (if (>= burn-block-height (get end-block auction-data))
            (begin
              (map-set auctions
                { auction-id: auction-id }
                (merge auction-data { is-active: false })
              )
              (var-set total-auctions-completed (+ (var-get total-auctions-completed) u1))
              (ok true)
            )
            ERR-INVALID-AUCTION
          )
          ERR-UNAUTHORIZED
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (withdraw-bid (auction-id uint))
  (let (
    (auction (map-get? auctions { auction-id: auction-id }))
    (user-bid (map-get? bids { auction-id: auction-id, bidder: tx-sender }))
  )
    (if (is-some auction)
      (let ((auction-data (unwrap! auction ERR-NOT-FOUND)))
        (if (is-some user-bid)
          (let ((bid-data (unwrap! user-bid ERR-NOT-FOUND)))
            (if (not (get is-active auction-data))
              (begin
                (map-delete bids { auction-id: auction-id, bidder: tx-sender })
                (ok true)
              )
              ERR-AUCTION-CLOSED
            )
          )
          ERR-NOT-FOUND
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (deposit-funds)
  (let ((current-balance (map-get? user-balance { user: tx-sender })))
    (match current-balance
      existing-balance
      (map-set user-balance
        { user: tx-sender }
        (merge existing-balance { balance: (+ (get balance existing-balance) u1000) })
      )
      (map-set user-balance
        { user: tx-sender }
        { balance: u1000, locked-amount: u0 }
      )
    )
    (ok true)
  )
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-user-bid (auction-id uint) (bidder principal))
  (map-get? bids { auction-id: auction-id, bidder: bidder })
)

(define-read-only (get-user-balance (user principal))
  (map-get? user-balance { user: user })
)

(define-read-only (get-auction-counter)
  (var-get auction-counter)
)

(define-read-only (get-total-auctions-completed)
  (var-get total-auctions-completed)
)

(define-read-only (is-auction-active (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction-data (and (get is-active auction-data) (< burn-block-height (get end-block auction-data)))
    false
  )
)

(define-read-only (get-highest-bidder (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction-data (get highest-bidder auction-data)
    none
  )
)
