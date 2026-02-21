;; title: art_auction_bidding_platform
;; version: 1.0.0
;; summary: Smart contract for Art Auction Bidding Platform

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-AUCTION-NOT-FOUND (err u101))
(define-constant ERR-INVALID-BID (err u102))
(define-constant ERR-AUCTION-ENDED (err u103))
(define-constant ERR-AUCTION-NOT-STARTED (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-INVALID-RESERVE-PRICE (err u106))
(define-constant ERR-AUCTION-ALREADY-EXISTS (err u107))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MINIMUM-BID-INCREMENT u100)

;; Data structures

;; Store auction details
(define-map auctions
  { auction-id: uint }
  {
    creator: principal,
    art-title: (string-ascii 256),
    art-description: (string-ascii 1024),
    reserve-price: uint,
    current-bid: uint,
    highest-bidder: (optional principal),
    start-block: uint,
    end-block: uint,
    settled: bool,
    image-uri: (string-ascii 256)
  }
)

;; Track bid history for each auction
(define-map bid-history
  { auction-id: uint, bid-index: uint }
  {
    bidder: principal,
    amount: uint,
    bid-block: uint
  }
)

;; Track bid count per auction
(define-map bid-count
  { auction-id: uint }
  { count: uint }
)

;; Track user balances for refunds
(define-map user-balances
  { user: principal }
  { amount: uint }
)

;; Counter for auction IDs
(define-data-var next-auction-id uint u1)

;; Counter for total auctions settled
(define-data-var total-auctions-settled uint u0)

;; Public function to create a new auction
(define-public (create-auction
  (art-title (string-ascii 256))
  (art-description (string-ascii 1024))
  (reserve-price uint)
  (duration-blocks uint)
  (image-uri (string-ascii 256))
)
  (let
    (
      (auction-id (var-get next-auction-id))
      (start-block burn-block-height)
      (end-block (+ burn-block-height duration-blocks))
    )
    (asserts! (> reserve-price u0) ERR-INVALID-RESERVE-PRICE)
    (asserts! (> duration-blocks u0) ERR-INVALID-RESERVE-PRICE)
    
    (map-insert auctions
      { auction-id: auction-id }
      {
        creator: tx-sender,
        art-title: art-title,
        art-description: art-description,
        reserve-price: reserve-price,
        current-bid: u0,
        highest-bidder: none,
        start-block: start-block,
        end-block: end-block,
        settled: false,
        image-uri: image-uri
      }
    )
    
    (map-insert bid-count { auction-id: auction-id } { count: u0 })
    (var-set next-auction-id (+ auction-id u1))
    
    (ok auction-id)
  )
)

;; Public function to place a bid
(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let
    (
      (auction (unwrap! (map-get? auctions { auction-id: auction-id }) ERR-AUCTION-NOT-FOUND))
      (current-bid (get current-bid auction))
      (highest-bidder (get highest-bidder auction))
      (start-block (get start-block auction))
      (end-block (get end-block auction))
      (current-block burn-block-height)
      (bid-idx (unwrap! (map-get? bid-count { auction-id: auction-id }) ERR-AUCTION-NOT-FOUND))
    )
    
    (asserts! (>= current-block start-block) ERR-AUCTION-NOT-STARTED)
    (asserts! (< current-block end-block) ERR-AUCTION-ENDED)
    (asserts! (not (get settled auction)) ERR-AUCTION-ENDED)
    (asserts! (> bid-amount u0) ERR-INVALID-BID)
    
    (if (is-some highest-bidder)
      (asserts! (>= bid-amount (+ current-bid MINIMUM-BID-INCREMENT)) ERR-INVALID-BID)
      (asserts! (>= bid-amount (get reserve-price auction)) ERR-INVALID-BID)
    )
    
    (if (is-some highest-bidder)
      (let
        (
          (prev-bidder (unwrap! highest-bidder ERR-UNAUTHORIZED))
          (prev-balance (default-to { amount: u0 } (map-get? user-balances { user: prev-bidder })))
        )
        (map-set user-balances
          { user: prev-bidder }
          { amount: (+ (get amount prev-balance) current-bid) }
        )
      )
      true
    )
    
    (map-set auctions
      { auction-id: auction-id }
      (merge auction
        {
          current-bid: bid-amount,
          highest-bidder: (some tx-sender)
        }
      )
    )
    
    (let
      (
        (new-bid-idx (+ (get count bid-idx) u1))
      )
      (map-insert bid-history
        { auction-id: auction-id, bid-index: new-bid-idx }
        {
          bidder: tx-sender,
          amount: bid-amount,
          bid-block: current-block
        }
      )
      (map-set bid-count
        { auction-id: auction-id }
        { count: new-bid-idx }
      )
    )
    
    (ok bid-amount)
  )
)

;; Public function to settle an auction
(define-public (settle-auction (auction-id uint))
  (let
    (
      (auction (unwrap! (map-get? auctions { auction-id: auction-id }) ERR-AUCTION-NOT-FOUND))
      (end-block (get end-block auction))
      (current-block burn-block-height)
    )
    
    (asserts! (>= current-block end-block) ERR-AUCTION-NOT-STARTED)
    (asserts! (not (get settled auction)) ERR-AUCTION-ENDED)
    
    (map-set auctions
      { auction-id: auction-id }
      (merge auction { settled: true })
    )
    
    (var-set total-auctions-settled (+ (var-get total-auctions-settled) u1))
    
    (ok true)
  )
)

;; Public function to claim refund
(define-public (claim-refund)
  (let
    (
      (balance (unwrap! (map-get? user-balances { user: tx-sender }) ERR-INSUFFICIENT-BALANCE))
    )
    
    (asserts! (> (get amount balance) u0) ERR-INSUFFICIENT-BALANCE)
    
    (map-delete user-balances { user: tx-sender })
    
    (ok (get amount balance))
  )
)

;; Read-only function to get auction details
(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

;; Read-only function to get user balance
(define-read-only (get-user-balance (user principal))
  (default-to u0
    (get amount (map-get? user-balances { user: user }))
  )
)
