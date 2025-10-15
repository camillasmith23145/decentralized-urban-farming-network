;; Local Food Marketplace
;; Connects urban farms with local consumers and restaurants, manages harvest distribution,
;; handles payment processing, tracks food miles reduction, and promotes local food systems

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u600))
(define-constant ERR-NOT-FOUND (err u601))
(define-constant ERR-INVALID-PARAMS (err u602))
(define-constant ERR-INSUFFICIENT-STOCK (err u603))
(define-constant ERR-PAYMENT-FAILED (err u604))
(define-constant PLATFORM-FEE u250) ;; 2.5% in basis points

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var total-food-miles-saved uint u0)
(define-data-var total-marketplace-volume uint u0)

;; Data Maps
(define-map produce-listings
  { listing-id: uint }
  {
    farm-id: uint,
    farmer-address: principal,
    produce-type: (string-ascii 50),
    quantity-available: uint,
    unit-price: uint,
    harvest-date: uint,
    expiry-date: uint,
    quality-grade: (string-ascii 20),
    organic-certified: bool,
    location: (string-ascii 100),
    delivery-options: (list 5 (string-ascii 30)),
    listing-status: (string-ascii 20),
    created-at: uint
  }
)

(define-map customer-orders
  { order-id: uint }
  {
    customer-address: principal,
    listing-id: uint,
    quantity-ordered: uint,
    total-price: uint,
    delivery-address: (string-ascii 200),
    delivery-method: (string-ascii 30),
    order-status: (string-ascii 20),
    payment-status: (string-ascii 20),
    order-date: uint,
    delivery-date: uint
  }
)

(define-map delivery-tracking
  { order-id: uint }
  {
    pickup-time: uint,
    delivery-time: uint,
    delivery-person: principal,
    food-miles: uint,
    delivery-status: (string-ascii 20),
    customer-rating: uint,
    delivery-notes: (string-ascii 200)
  }
)

(define-map payment-records
  { order-id: uint }
  {
    payment-amount: uint,
    platform-fee: uint,
    farmer-payout: uint,
    payment-method: (string-ascii 20),
    transaction-hash: (buff 32),
    processed-at: uint
  }
)

(define-map environmental-impact
  { period: uint }
  {
    total-orders: uint,
    food-miles-saved: uint,
    carbon-reduction: uint,
    local-economy-impact: uint,
    farms-supported: uint
  }
)

;; Private Functions
(define-private (calculate-food-miles (farm-location (string-ascii 100)) (delivery-location (string-ascii 200)))
  ;; Simplified calculation - in practice would use geolocation
  (if (is-eq farm-location "urban")
    u5  ;; 5 miles for urban farms
    u25 ;; 25 miles for other locations
  )
)

(define-private (calculate-platform-fee (total-amount uint))
  (/ (* total-amount PLATFORM-FEE) u10000)
)

(define-private (process-farmer-payout (total-amount uint) (platform-fee uint))
  (- total-amount platform-fee)
)

;; Public Functions
(define-public (list-produce (farm-id uint) (produce-type (string-ascii 50)) (quantity uint) (unit-price uint) (expiry-date uint))
  (let (
    (listing-id (var-get next-listing-id))
  )
    (asserts! (> quantity u0) ERR-INVALID-PARAMS)
    (asserts! (> unit-price u0) ERR-INVALID-PARAMS)
    (asserts! (> expiry-date burn-block-height) ERR-INVALID-PARAMS)
    
    (map-set produce-listings
      { listing-id: listing-id }
      {
        farm-id: farm-id,
        farmer-address: tx-sender,
        produce-type: produce-type,
        quantity-available: quantity,
        unit-price: unit-price,
        harvest-date: burn-block-height,
        expiry-date: expiry-date,
        quality-grade: "premium",
        organic-certified: true,
        location: "urban",
        delivery-options: (list "pickup" "delivery" "farmers-market"),
        listing-status: "active",
        created-at: burn-block-height
      }
    )
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

(define-public (place-order (listing-id uint) (quantity uint) (delivery-address (string-ascii 200)) (delivery-method (string-ascii 30)))
  (let (
    (listing (unwrap! (map-get? produce-listings { listing-id: listing-id }) ERR-NOT-FOUND))
    (order-id (var-get next-order-id))
    (total-price (* quantity (get unit-price listing)))
  )
    (asserts! (> quantity u0) ERR-INVALID-PARAMS)
    (asserts! (>= (get quantity-available listing) quantity) ERR-INSUFFICIENT-STOCK)
    (asserts! (is-eq (get listing-status listing) "active") ERR-INVALID-PARAMS)
    
    ;; Create order
    (map-set customer-orders
      { order-id: order-id }
      {
        customer-address: tx-sender,
        listing-id: listing-id,
        quantity-ordered: quantity,
        total-price: total-price,
        delivery-address: delivery-address,
        delivery-method: delivery-method,
        order-status: "pending",
        payment-status: "pending",
        order-date: burn-block-height,
        delivery-date: (+ burn-block-height u144) ;; Next day delivery
      }
    )
    
    ;; Update listing quantity
    (map-set produce-listings
      { listing-id: listing-id }
      (merge listing {
        quantity-available: (- (get quantity-available listing) quantity)
      })
    )
    
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

(define-public (process-payment (order-id uint))
  (let (
    (order (unwrap! (map-get? customer-orders { order-id: order-id }) ERR-NOT-FOUND))
    (total-amount (get total-price order))
    (platform-fee (calculate-platform-fee total-amount))
    (farmer-payout (process-farmer-payout total-amount platform-fee))
  )
    (asserts! (is-eq tx-sender (get customer-address order)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get payment-status order) "pending") ERR-INVALID-PARAMS)
    
    ;; Process STX payment
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    ;; Record payment
    (map-set payment-records
      { order-id: order-id }
      {
        payment-amount: total-amount,
        platform-fee: platform-fee,
        farmer-payout: farmer-payout,
        payment-method: "stx",
        transaction-hash: 0x00,
        processed-at: burn-block-height
      }
    )
    
    ;; Update order payment status
    (map-set customer-orders
      { order-id: order-id }
      (merge order {
        payment-status: "completed",
        order-status: "confirmed"
      })
    )
    
    (var-set total-marketplace-volume (+ (var-get total-marketplace-volume) total-amount))
    (ok true)
  )
)

(define-public (track-delivery (order-id uint) (delivery-person principal))
  (let (
    (order (unwrap! (map-get? customer-orders { order-id: order-id }) ERR-NOT-FOUND))
    (listing (unwrap! (map-get? produce-listings { listing-id: (get listing-id order) }) ERR-NOT-FOUND))
    (food-miles (calculate-food-miles (get location listing) (get delivery-address order)))
  )
    (asserts! (is-eq (get order-status order) "confirmed") ERR-INVALID-PARAMS)
    
    (map-set delivery-tracking
      { order-id: order-id }
      {
        pickup-time: burn-block-height,
        delivery-time: (+ burn-block-height u6), ;; 6 blocks later
        delivery-person: delivery-person,
        food-miles: food-miles,
        delivery-status: "in-transit",
        customer-rating: u0,
        delivery-notes: "Fresh delivery from local farm"
      }
    )
    
    ;; Update environmental impact
    (var-set total-food-miles-saved (+ (var-get total-food-miles-saved) food-miles))
    
    (ok food-miles)
  )
)

(define-public (calculate-food-miles-reduction (order-id uint))
  (let (
    (delivery (unwrap! (map-get? delivery-tracking { order-id: order-id }) ERR-NOT-FOUND))
    (typical-food-miles u1500) ;; Average food miles for non-local produce
    (actual-miles (get food-miles delivery))
    (miles-saved (- typical-food-miles actual-miles))
  )
    (map-set environmental-impact
      { period: burn-block-height }
      {
        total-orders: u1,
        food-miles-saved: miles-saved,
        carbon-reduction: (/ miles-saved u10), ;; Simplified carbon calculation
        local-economy-impact: u100,
        farms-supported: u1
      }
    )
    (ok miles-saved)
  )
)

;; Read-only functions
(define-read-only (get-listing (listing-id uint))
  (map-get? produce-listings { listing-id: listing-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? customer-orders { order-id: order-id })
)

(define-read-only (get-delivery-tracking (order-id uint))
  (map-get? delivery-tracking { order-id: order-id })
)

(define-read-only (get-payment-record (order-id uint))
  (map-get? payment-records { order-id: order-id })
)

(define-read-only (get-environmental-impact (period uint))
  (map-get? environmental-impact { period: period })
)

(define-read-only (get-marketplace-stats)
  {
    total-volume: (var-get total-marketplace-volume),
    food-miles-saved: (var-get total-food-miles-saved)
  }
)

