;; title: second_hand_clothing_marketplace
;; version: 1.0.0
;; summary: Smart contract for Second Hand Clothing Marketplace

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PRICE u400)
(define-constant ERR-ITEM-SOLD u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var listing-nonce uint u0)
(define-data-var total-sales uint u0)

(define-map listings
  { id: uint }
  {
    seller: principal,
    title: (string-ascii 100),
    size: (string-ascii 10),
    condition: (string-ascii 20),
    price: uint,
    sold: bool,
    created-at: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-map purchase-history
  { listing-id: uint }
  {
    buyer: principal,
    price: uint,
    purchased-at: uint
  }
)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings { id: listing-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-total-sales)
  (ok (var-get total-sales))
)

(define-public (create-listing (title (string-ascii 100)) (size (string-ascii 10)) (condition (string-ascii 20)) (price uint))
  (if (> price u0)
    (let ((new-id (var-get listing-nonce)))
      (map-set listings
        { id: new-id }
        {
          seller: tx-sender,
          title: title,
          size: size,
          condition: condition,
          price: price,
          sold: false,
          created-at: burn-block-height
        }
      )
      (var-set listing-nonce (+ new-id u1))
      (ok new-id)
    )
    (err ERR-INVALID-PRICE)
  )
)

(define-public (purchase-listing (listing-id uint) (amount uint))
  (match (map-get? listings { id: listing-id })
    listing (if (get sold listing)
      (err ERR-ITEM-SOLD)
      (if (>= amount (get price listing))
        (let ((seller (get seller listing)))
          (map-set listings
            { id: listing-id }
            (merge listing { sold: true })
          )
          (map-set purchase-history
            { listing-id: listing-id }
            {
              buyer: tx-sender,
              price: (get price listing),
              purchased-at: burn-block-height
            }
          )
          (var-set total-sales (+ (var-get total-sales) u1))
          (ok true)
        )
        (err ERR-INSUFFICIENT-FUNDS)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deposit (amount uint))
  (let ((current-balance (get-user-balance tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

(define-public (withdraw (amount uint))
  (let ((current-balance (get-user-balance tx-sender)))
    (if (>= current-balance amount)
      (begin
        (map-set user-balances
          { user: tx-sender }
          { balance: (- current-balance amount) }
        )
        (ok true)
      )
      (err ERR-INSUFFICIENT-FUNDS)
    )
  )
)

(define-public (get-purchase-history (listing-id uint))
  (match (map-get? purchase-history { listing-id: listing-id })
    purchase (ok purchase)
    (err ERR-NOT-FOUND)
  )
)
