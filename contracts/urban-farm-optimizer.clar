;; Urban Farm Optimizer
;; Optimizes urban farming yields through data analytics, coordinates resource sharing,
;; manages seasonal planning, tracks crop performance, and maximizes urban food production

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u500))
(define-constant ERR-NOT-FOUND (err u501))
(define-constant ERR-INVALID-PARAMS (err u502))
(define-constant ERR-RESOURCE-UNAVAILABLE (err u503))
(define-constant ERR-SEASON-MISMATCH (err u504))

;; Data Variables
(define-data-var next-farm-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var current-season uint u1) ;; 1=Spring, 2=Summer, 3=Fall, 4=Winter
(define-data-var total-urban-yield uint u0)

;; Data Maps
(define-map urban-farms
  { farm-id: uint }
  {
    farmer-address: principal,
    farm-name: (string-ascii 100),
    location: (string-ascii 100),
    farm-type: (string-ascii 30), ;; rooftop, vertical, community
    total-area: uint, ;; in square feet
    active-plots: uint,
    crop-types: (list 10 (string-ascii 30)),
    yield-efficiency: uint, ;; percentage
    resource-needs: (list 5 (string-ascii 30)),
    registration-date: uint,
    is-active: bool
  }
)

(define-map crop-yields
  { farm-id: uint, crop-type: (string-ascii 30), season: uint }
  {
    planted-area: uint,
    expected-yield: uint,
    actual-yield: uint,
    harvest-date: uint,
    quality-rating: uint,
    weather-conditions: (string-ascii 50),
    fertilizer-used: (string-ascii 50),
    pest-issues: bool,
    recorded-by: principal
  }
)

(define-map shared-resources
  { resource-id: uint }
  {
    resource-type: (string-ascii 30),
    owner-farm-id: uint,
    quantity-available: uint,
    cost-per-unit: uint,
    sharing-terms: (string-ascii 100),
    location-radius: uint,
    availability-period: uint,
    is-available: bool
  }
)

(define-map planting-recommendations
  { farm-id: uint, season: uint }
  {
    recommended-crops: (list 10 (string-ascii 30)),
    planting-schedule: (list 10 { crop: (string-ascii 30), week: uint }),
    resource-requirements: (list 5 (string-ascii 30)),
    expected-total-yield: uint,
    profit-projection: uint,
    sustainability-score: uint,
    last-updated: uint
  }
)

(define-map performance-metrics
  { farm-id: uint, period: uint }
  {
    total-yield: uint,
    yield-per-sqft: uint,
    resource-efficiency: uint,
    profit-margin: uint,
    sustainability-rating: uint,
    crop-diversity: uint,
    season-performance: (list 4 uint)
  }
)

;; Private Functions
(define-private (calculate-yield-efficiency (expected uint) (actual uint))
  (if (> expected u0)
    (/ (* actual u100) expected)
    u0
  )
)

(define-private (optimize-crop-rotation (current-crops (list 10 (string-ascii 30))) (season uint))
  (let (
    (base-recommendations (list "tomatoes" "lettuce" "herbs" "peppers"))
    (season-specific (if (is-eq season u1) ;; Spring
                      (list "spinach" "peas" "radishes")
                      (list "kale" "carrots" "onions")))
  )
    (concat base-recommendations season-specific)
  )
)

(define-private (calculate-sustainability-score (crop-diversity uint) (resource-efficiency uint) (pest-usage bool))
  (let (
    (diversity-bonus (* crop-diversity u10))
    (efficiency-bonus (/ resource-efficiency u2))
    (pest-penalty (if pest-usage u20 u0))
  )
    (- (+ diversity-bonus efficiency-bonus) pest-penalty)
  )
)

;; Public Functions
(define-public (register-farm (farm-name (string-ascii 100)) (location (string-ascii 100)) (farm-type (string-ascii 30)) (total-area uint))
  (let (
    (farm-id (var-get next-farm-id))
  )
    (asserts! (> (len farm-name) u0) ERR-INVALID-PARAMS)
    (asserts! (> total-area u0) ERR-INVALID-PARAMS)
    (asserts! (or (is-eq farm-type "rooftop") (or (is-eq farm-type "vertical") (is-eq farm-type "community"))) ERR-INVALID-PARAMS)
    
    (map-set urban-farms
      { farm-id: farm-id }
      {
        farmer-address: tx-sender,
        farm-name: farm-name,
        location: location,
        farm-type: farm-type,
        total-area: total-area,
        active-plots: u1,
        crop-types: (list),
        yield-efficiency: u75,
        resource-needs: (list "water" "fertilizer" "seeds"),
        registration-date: burn-block-height,
        is-active: true
      }
    )
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

(define-public (log-yield-data (farm-id uint) (crop-type (string-ascii 30)) (planted-area uint) (actual-yield uint) (quality-rating uint))
  (let (
    (farm (unwrap! (map-get? urban-farms { farm-id: farm-id }) ERR-NOT-FOUND))
    (season (var-get current-season))
  )
    (asserts! (is-eq tx-sender (get farmer-address farm)) ERR-UNAUTHORIZED)
    (asserts! (> actual-yield u0) ERR-INVALID-PARAMS)
    (asserts! (>= quality-rating u1) ERR-INVALID-PARAMS)
    (asserts! (<= quality-rating u100) ERR-INVALID-PARAMS)
    
    (map-set crop-yields
      { farm-id: farm-id, crop-type: crop-type, season: season }
      {
        planted-area: planted-area,
        expected-yield: (* planted-area u50), ;; Estimated 50 units per area
        actual-yield: actual-yield,
        harvest-date: burn-block-height,
        quality-rating: quality-rating,
        weather-conditions: "optimal",
        fertilizer-used: "organic",
        pest-issues: false,
        recorded-by: tx-sender
      }
    )
    
    ;; Update total urban yield
    (var-set total-urban-yield (+ (var-get total-urban-yield) actual-yield))
    
    ;; Update farm efficiency
    (let (
      (efficiency (calculate-yield-efficiency (* planted-area u50) actual-yield))
    )
      (map-set urban-farms
        { farm-id: farm-id }
        (merge farm { yield-efficiency: efficiency })
      )
    )
    (ok true)
  )
)

(define-public (share-resources (resource-type (string-ascii 30)) (quantity uint) (cost-per-unit uint) (sharing-terms (string-ascii 100)))
  (let (
    (resource-id (var-get next-resource-id))
    ;; Find farmer's farm-id (simplified - would lookup by tx-sender)
    (farm-id u1) ;; Simplified lookup
  )
    (asserts! (> quantity u0) ERR-INVALID-PARAMS)
    (asserts! (> (len resource-type) u0) ERR-INVALID-PARAMS)
    
    (map-set shared-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        owner-farm-id: farm-id,
        quantity-available: quantity,
        cost-per-unit: cost-per-unit,
        sharing-terms: sharing-terms,
        location-radius: u50, ;; 50 mile radius
        availability-period: (+ burn-block-height u4320), ;; 30 days
        is-available: true
      }
    )
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

(define-public (optimize-planting (farm-id uint))
  (let (
    (farm (unwrap! (map-get? urban-farms { farm-id: farm-id }) ERR-NOT-FOUND))
    (season (var-get current-season))
    (current-crops (get crop-types farm))
    (optimized-crops (optimize-crop-rotation current-crops season))
  )
    (asserts! (is-eq tx-sender (get farmer-address farm)) ERR-UNAUTHORIZED)
    
    (map-set planting-recommendations
      { farm-id: farm-id, season: season }
      {
        recommended-crops: optimized-crops,
        planting-schedule: (list { crop: "tomatoes", week: u1 } { crop: "lettuce", week: u2 }),
        resource-requirements: (list "water" "fertilizer" "mulch"),
        expected-total-yield: (* (get total-area farm) u75),
        profit-projection: (* (get total-area farm) u150),
        sustainability-score: u85,
        last-updated: burn-block-height
      }
    )
    (ok optimized-crops)
  )
)

(define-public (track-performance (farm-id uint))
  (let (
    (farm (unwrap! (map-get? urban-farms { farm-id: farm-id }) ERR-NOT-FOUND))
    (period burn-block-height)
  )
    (asserts! (is-eq tx-sender (get farmer-address farm)) ERR-UNAUTHORIZED)
    
    (let (
      (yield-per-sqft (/ (var-get total-urban-yield) (get total-area farm)))
      (sustainability (calculate-sustainability-score u8 (get yield-efficiency farm) false))
    )
      (map-set performance-metrics
        { farm-id: farm-id, period: period }
        {
          total-yield: (var-get total-urban-yield),
          yield-per-sqft: yield-per-sqft,
          resource-efficiency: (get yield-efficiency farm),
          profit-margin: u25,
          sustainability-rating: sustainability,
          crop-diversity: u8,
          season-performance: (list u75 u80 u85 u70)
        }
      )
      (ok {
        efficiency: yield-per-sqft,
        sustainability: sustainability,
        total-yield: (var-get total-urban-yield)
      })
    )
  )
)

;; Read-only functions
(define-read-only (get-farm (farm-id uint))
  (map-get? urban-farms { farm-id: farm-id })
)

(define-read-only (get-crop-yield (farm-id uint) (crop-type (string-ascii 30)) (season uint))
  (map-get? crop-yields { farm-id: farm-id, crop-type: crop-type, season: season })
)

(define-read-only (get-shared-resource (resource-id uint))
  (map-get? shared-resources { resource-id: resource-id })
)

(define-read-only (get-planting-recommendations (farm-id uint) (season uint))
  (map-get? planting-recommendations { farm-id: farm-id, season: season })
)

(define-read-only (get-performance-metrics (farm-id uint) (period uint))
  (map-get? performance-metrics { farm-id: farm-id, period: period })
)

(define-read-only (get-total-urban-yield)
  (var-get total-urban-yield)
)

