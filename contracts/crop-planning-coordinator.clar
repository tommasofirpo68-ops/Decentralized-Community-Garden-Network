;; crop-planning-coordinator
;; Seasonal crop planning system with climate data integration and community need-based planting recommendations

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-SEASON (err u102))
(define-constant ERR-INVALID-CROP (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-QUANTITY (err u105))

(define-constant CONTRACT-OWNER tx-sender)

;; Season definitions
(define-constant SEASON-SPRING u1)
(define-constant SEASON-SUMMER u2)
(define-constant SEASON-FALL u3)
(define-constant SEASON-WINTER u4)

;; Crop types
(define-constant CROP-VEGETABLES u1)
(define-constant CROP-FRUITS u2)
(define-constant CROP-HERBS u3)
(define-constant CROP-GRAINS u4)

;; data maps and vars

;; Garden registration
(define-map gardens
  { garden-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    location: (string-ascii 128),
    size: uint,
    active: bool
  }
)

;; Crop planning data
(define-map crop-plans
  { garden-id: uint, season: uint, crop-type: uint }
  {
    crop-name: (string-ascii 64),
    planned-quantity: uint,
    planted-quantity: uint,
    expected-yield: uint,
    planting-date: uint,
    harvest-date: uint,
    status: (string-ascii 32)
  }
)

;; Community nutritional needs
(define-map community-needs
  { community-id: uint, crop-type: uint }
  {
    required-quantity: uint,
    priority-level: uint,
    current-supply: uint
  }
)

;; Climate data integration
(define-map climate-data
  { season: uint, region: (string-ascii 64) }
  {
    temperature-avg: uint,
    rainfall-avg: uint,
    humidity-avg: uint,
    optimal-crops: (list 10 uint)
  }
)

;; Seasonal recommendations
(define-map seasonal-recommendations
  { garden-id: uint, season: uint }
  {
    recommended-crops: (list 10 uint),
    priority-score: uint,
    community-alignment: uint,
    climate-suitability: uint
  }
)

;; Counter for unique IDs
(define-data-var garden-counter uint u0)
(define-data-var community-counter uint u0)
(define-data-var current-season uint SEASON-SPRING)

;; private functions

(define-private (is-valid-season (season uint))
  (or (is-eq season SEASON-SPRING)
      (is-eq season SEASON-SUMMER)
      (is-eq season SEASON-FALL)
      (is-eq season SEASON-WINTER))
)

(define-private (is-valid-crop-type (crop-type uint))
  (or (is-eq crop-type CROP-VEGETABLES)
      (is-eq crop-type CROP-FRUITS)
      (is-eq crop-type CROP-HERBS)
      (is-eq crop-type CROP-GRAINS))
)

(define-private (calculate-priority-score (garden-id uint) (crop-type uint))
  (let (
    (community-need (default-to { required-quantity: u0, priority-level: u1, current-supply: u0 }
                                 (map-get? community-needs { community-id: u1, crop-type: crop-type })))
    (supply-gap (if (> (get required-quantity community-need) (get current-supply community-need))
                   (- (get required-quantity community-need) (get current-supply community-need))
                   u0))
  )
    (* (get priority-level community-need) supply-gap)
  )
)

(define-private (get-climate-suitability (season uint) (crop-type uint) (region (string-ascii 64)))
  (let (
    (climate (map-get? climate-data { season: season, region: region }))
  )
    (match climate
      climate-info
        (if (is-some (index-of (get optimal-crops climate-info) crop-type))
            u100
            u50)
      u25
    )
  )
)

;; public functions

;; Garden management
(define-public (register-garden (name (string-ascii 64)) (location (string-ascii 128)) (size uint))
  (let (
    (garden-id (+ (var-get garden-counter) u1))
  )
    (map-set gardens
      { garden-id: garden-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        size: size,
        active: true
      }
    )
    (var-set garden-counter garden-id)
    (ok garden-id)
  )
)

(define-public (update-garden-status (garden-id uint) (active bool))
  (let (
    (garden (unwrap! (map-get? gardens { garden-id: garden-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (map-set gardens
      { garden-id: garden-id }
      (merge garden { active: active })
    )
    (ok true)
  )
)

;; Crop planning functions
(define-public (create-crop-plan
                (garden-id uint)
                (season uint)
                (crop-type uint)
                (crop-name (string-ascii 64))
                (planned-quantity uint)
                (planting-date uint)
                (harvest-date uint))
  (let (
    (garden (unwrap! (map-get? gardens { garden-id: garden-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-valid-season season) ERR-INVALID-SEASON)
    (asserts! (is-valid-crop-type crop-type) ERR-INVALID-CROP)
    (asserts! (> planned-quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (is-none (map-get? crop-plans { garden-id: garden-id, season: season, crop-type: crop-type }))
              ERR-ALREADY-EXISTS)
    
    (map-set crop-plans
      { garden-id: garden-id, season: season, crop-type: crop-type }
      {
        crop-name: crop-name,
        planned-quantity: planned-quantity,
        planted-quantity: u0,
        expected-yield: (* planned-quantity u8),
        planting-date: planting-date,
        harvest-date: harvest-date,
        status: "planned"
      }
    )
    (ok true)
  )
)

(define-public (update-planting-status (garden-id uint) (season uint) (crop-type uint) (planted-quantity uint))
  (let (
    (garden (unwrap! (map-get? gardens { garden-id: garden-id }) ERR-NOT-FOUND))
    (plan (unwrap! (map-get? crop-plans { garden-id: garden-id, season: season, crop-type: crop-type }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= planted-quantity (get planned-quantity plan)) ERR-INVALID-QUANTITY)
    
    (map-set crop-plans
      { garden-id: garden-id, season: season, crop-type: crop-type }
      (merge plan {
        planted-quantity: planted-quantity,
        status: (if (is-eq planted-quantity (get planned-quantity plan))
                   "planted"
                   "partial")
      })
    )
    (ok true)
  )
)

;; Community needs management
(define-public (set-community-needs (community-id uint) (crop-type uint) (required-quantity uint) (priority-level uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-valid-crop-type crop-type) ERR-INVALID-CROP)
    (asserts! (> required-quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (and (>= priority-level u1) (<= priority-level u10)) ERR-INVALID-QUANTITY)
    
    (map-set community-needs
      { community-id: community-id, crop-type: crop-type }
      {
        required-quantity: required-quantity,
        priority-level: priority-level,
        current-supply: u0
      }
    )
    (ok true)
  )
)

;; Climate data management
(define-public (update-climate-data
                (season uint)
                (region (string-ascii 64))
                (temperature-avg uint)
                (rainfall-avg uint)
                (humidity-avg uint)
                (optimal-crops (list 10 uint)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-valid-season season) ERR-INVALID-SEASON)
    
    (map-set climate-data
      { season: season, region: region }
      {
        temperature-avg: temperature-avg,
        rainfall-avg: rainfall-avg,
        humidity-avg: humidity-avg,
        optimal-crops: optimal-crops
      }
    )
    (ok true)
  )
)

;; Generate seasonal recommendations
(define-public (generate-recommendations (garden-id uint) (season uint) (region (string-ascii 64)))
  (let (
    (garden (unwrap! (map-get? gardens { garden-id: garden-id }) ERR-NOT-FOUND))
    (climate (map-get? climate-data { season: season, region: region }))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-valid-season season) ERR-INVALID-SEASON)
    
    (let (
      (recommended-crops (match climate
                           climate-info (get optimal-crops climate-info)
                           (list CROP-VEGETABLES CROP-HERBS)))
      (priority-score (calculate-priority-score garden-id CROP-VEGETABLES))
      (climate-suitability (get-climate-suitability season CROP-VEGETABLES region))
    )
      (map-set seasonal-recommendations
        { garden-id: garden-id, season: season }
        {
          recommended-crops: recommended-crops,
          priority-score: priority-score,
          community-alignment: (if (> priority-score u50) u100 u50),
          climate-suitability: climate-suitability
        }
      )
      (ok recommended-crops)
    )
  )
)

;; Read-only functions
(define-read-only (get-garden (garden-id uint))
  (map-get? gardens { garden-id: garden-id })
)

(define-read-only (get-crop-plan (garden-id uint) (season uint) (crop-type uint))
  (map-get? crop-plans { garden-id: garden-id, season: season, crop-type: crop-type })
)

(define-read-only (get-community-needs (community-id uint) (crop-type uint))
  (map-get? community-needs { community-id: community-id, crop-type: crop-type })
)

(define-read-only (get-seasonal-recommendations (garden-id uint) (season uint))
  (map-get? seasonal-recommendations { garden-id: garden-id, season: season })
)

(define-read-only (get-climate-data (season uint) (region (string-ascii 64)))
  (map-get? climate-data { season: season, region: region })
)

(define-read-only (get-current-season)
  (var-get current-season)
)

(define-public (set-current-season (season uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-valid-season season) ERR-INVALID-SEASON)
    (var-set current-season season)
    (ok true)
  )
)
