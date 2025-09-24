;; harvest-distribution-system
;; Automated distribution of garden produce to food banks, community kitchens, and local markets

;; constants
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-NOT-FOUND (err u301))
(define-constant ERR-INVALID-QUANTITY (err u302))
(define-constant ERR-INSUFFICIENT-HARVEST (err u303))
(define-constant ERR-INVALID-STATUS (err u304))
(define-constant ERR-DELIVERY-FAILED (err u305))
(define-constant ERR-ALREADY-EXISTS (err u306))
(define-constant ERR-INVALID-RECIPIENT (err u307))

(define-constant CONTRACT-OWNER tx-sender)

;; Recipient types
(define-constant RECIPIENT-FOOD-BANK u1)
(define-constant RECIPIENT-COMMUNITY-KITCHEN u2)
(define-constant RECIPIENT-LOCAL-MARKET u3)
(define-constant RECIPIENT-INDIVIDUAL u4)

;; Distribution status
(define-constant STATUS-HARVESTED u1)
(define-constant STATUS-ALLOCATED u2)
(define-constant STATUS-IN-TRANSIT u3)
(define-constant STATUS-DELIVERED u4)
(define-constant STATUS-EXPIRED u5)

;; Priority levels
(define-constant PRIORITY-HIGH u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-LOW u3)

;; data maps and vars

;; Garden registration for harvest distribution
(define-map distribution-gardens
  { garden-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    location: (string-ascii 128),
    certified-organic: bool,
    total-harvests: uint,
    total-distributed: uint,
    active: bool
  }
)

;; Harvest records
(define-map harvests
  { harvest-id: uint }
  {
    garden-id: uint,
    crop-name: (string-ascii 64),
    quantity: uint,
    unit: (string-ascii 16),
    harvest-date: uint,
    expiry-date: uint,
    quality-grade: (string-ascii 16),
    nutritional-value: uint,
    status: uint,
    allocated-quantity: uint,
    remaining-quantity: uint,
    storage-location: (string-ascii 128)
  }
)

;; Recipients (food banks, community kitchens, markets)
(define-map recipients
  { recipient-id: uint }
  {
    name: (string-ascii 64),
    contact-person: (string-ascii 64),
    address: (string-ascii 256),
    recipient-type: uint,
    capacity: uint,
    priority-level: uint,
    dietary-restrictions: (string-ascii 128),
    delivery-schedule: (string-ascii 64),
    active: bool,
    total-received: uint
  }
)

;; Distribution allocations
(define-map distributions
  { distribution-id: uint }
  {
    harvest-id: uint,
    recipient-id: uint,
    quantity: uint,
    allocation-date: uint,
    scheduled-delivery: uint,
    actual-delivery: uint,
    status: uint,
    delivery-notes: (string-ascii 256),
    cost: uint,
    volunteer-assigned: uint
  }
)

;; Nutritional tracking
(define-map nutritional-impact
  { recipient-id: uint, period: uint }
  {
    total-calories: uint,
    protein-grams: uint,
    vitamin-content: uint,
    mineral-content: uint,
    people-served: uint,
    meals-provided: uint
  }
)

;; Volunteer coordination
(define-map volunteers
  { volunteer-id: uint }
  {
    name: (string-ascii 64),
    contact: (string-ascii 64),
    availability: (string-ascii 128),
    transport-capacity: uint,
    active-deliveries: uint,
    total-deliveries: uint,
    rating: uint,
    active: bool
  }
)

;; Distribution routes and logistics
(define-map delivery-routes
  { route-id: uint }
  {
    start-location: (string-ascii 128),
    end-location: (string-ascii 128),
    distance: uint,
    estimated-time: uint,
    cost-per-delivery: uint,
    volunteer-assigned: uint,
    active: bool
  }
)

;; Counter for unique IDs
(define-data-var garden-counter uint u0)
(define-data-var harvest-counter uint u0)
(define-data-var recipient-counter uint u0)
(define-data-var distribution-counter uint u0)
(define-data-var volunteer-counter uint u0)
(define-data-var route-counter uint u0)

;; Current timestamp placeholder
(define-data-var current-timestamp uint u0)

;; private functions

(define-private (is-valid-recipient-type (recipient-type uint))
  (or (is-eq recipient-type RECIPIENT-FOOD-BANK)
      (is-eq recipient-type RECIPIENT-COMMUNITY-KITCHEN)
      (is-eq recipient-type RECIPIENT-LOCAL-MARKET)
      (is-eq recipient-type RECIPIENT-INDIVIDUAL))
)

(define-private (is-valid-status (status uint))
  (or (is-eq status STATUS-HARVESTED)
      (is-eq status STATUS-ALLOCATED)
      (is-eq status STATUS-IN-TRANSIT)
      (is-eq status STATUS-DELIVERED)
      (is-eq status STATUS-EXPIRED))
)

(define-private (is-valid-priority (priority uint))
  (or (is-eq priority PRIORITY-HIGH)
      (is-eq priority PRIORITY-MEDIUM)
      (is-eq priority PRIORITY-LOW))
)

(define-private (calculate-nutritional-value (crop-name (string-ascii 64)) (quantity uint))
  ;; Simplified calculation - in real implementation would use lookup table
  (if (is-eq crop-name "tomatoes")
      (* quantity u18) ;; 18 calories per 100g
      (if (is-eq crop-name "lettuce")
          (* quantity u15)
          (* quantity u20))) ;; default 20 calories per 100g
)

(define-private (is-harvest-expired (harvest-id uint))
  (let (
    (harvest (unwrap! (map-get? harvests { harvest-id: harvest-id }) false))
  )
    (> (var-get current-timestamp) (get expiry-date harvest))
  )
)

(define-private (get-recipient-priority-score (recipient-id uint))
  (let (
    (recipient (unwrap! (map-get? recipients { recipient-id: recipient-id }) u0))
    (priority-level (get priority-level recipient))
  )
    (if (is-eq priority-level PRIORITY-HIGH)
        u100
        (if (is-eq priority-level PRIORITY-MEDIUM)
            u50
            u25))
  )
)

(define-private (allocate-harvest-to-recipient (harvest-id uint) (recipient-id uint) (quantity uint))
  (let (
    (harvest (unwrap! (map-get? harvests { harvest-id: harvest-id }) false))
    (recipient (unwrap! (map-get? recipients { recipient-id: recipient-id }) false))
    (distribution-id (+ (var-get distribution-counter) u1))
  )
    (asserts! (<= quantity (get remaining-quantity harvest)) false)
    (asserts! (get active recipient) false)
    
    ;; Create distribution record
    (map-set distributions
      { distribution-id: distribution-id }
      {
        harvest-id: harvest-id,
        recipient-id: recipient-id,
        quantity: quantity,
        allocation-date: (var-get current-timestamp),
        scheduled-delivery: (+ (var-get current-timestamp) u1), ;; Tomorrow
        actual-delivery: u0,
        status: STATUS-ALLOCATED,
        delivery-notes: "",
        cost: u0,
        volunteer-assigned: u0
      }
    )
    
    ;; Update harvest quantities
    (map-set harvests
      { harvest-id: harvest-id }
      (merge harvest {
        allocated-quantity: (+ (get allocated-quantity harvest) quantity),
        remaining-quantity: (- (get remaining-quantity harvest) quantity),
        status: (if (is-eq (- (get remaining-quantity harvest) quantity) u0)
                   STATUS-ALLOCATED
                   STATUS-HARVESTED)
      })
    )
    
    (var-set distribution-counter distribution-id)
    true
  )
)

;; public functions

;; Garden management
(define-public (register-distribution-garden (name (string-ascii 64)) (location (string-ascii 128)) (certified-organic bool))
  (let (
    (garden-id (+ (var-get garden-counter) u1))
  )
    (map-set distribution-gardens
      { garden-id: garden-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        certified-organic: certified-organic,
        total-harvests: u0,
        total-distributed: u0,
        active: true
      }
    )
    (var-set garden-counter garden-id)
    (ok garden-id)
  )
)

;; Harvest recording
(define-public (record-harvest
                (garden-id uint)
                (crop-name (string-ascii 64))
                (quantity uint)
                (unit (string-ascii 16))
                (expiry-days uint)
                (quality-grade (string-ascii 16))
                (storage-location (string-ascii 128)))
  (let (
    (garden (unwrap! (map-get? distribution-gardens { garden-id: garden-id }) ERR-NOT-FOUND))
    (harvest-id (+ (var-get harvest-counter) u1))
    (nutritional-value (calculate-nutritional-value crop-name quantity))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    
    (map-set harvests
      { harvest-id: harvest-id }
      {
        garden-id: garden-id,
        crop-name: crop-name,
        quantity: quantity,
        unit: unit,
        harvest-date: (var-get current-timestamp),
        expiry-date: (+ (var-get current-timestamp) expiry-days),
        quality-grade: quality-grade,
        nutritional-value: nutritional-value,
        status: STATUS-HARVESTED,
        allocated-quantity: u0,
        remaining-quantity: quantity,
        storage-location: storage-location
      }
    )
    
    ;; Update garden statistics
    (map-set distribution-gardens
      { garden-id: garden-id }
      (merge garden { total-harvests: (+ (get total-harvests garden) u1) })
    )
    
    (var-set harvest-counter harvest-id)
    (ok harvest-id)
  )
)

;; Recipient management
(define-public (register-recipient
                (name (string-ascii 64))
                (contact-person (string-ascii 64))
                (address (string-ascii 256))
                (recipient-type uint)
                (capacity uint)
                (priority-level uint)
                (dietary-restrictions (string-ascii 128))
                (delivery-schedule (string-ascii 64)))
  (let (
    (recipient-id (+ (var-get recipient-counter) u1))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-valid-recipient-type recipient-type) ERR-INVALID-RECIPIENT)
    (asserts! (is-valid-priority priority-level) ERR-INVALID-STATUS)
    (asserts! (> capacity u0) ERR-INVALID-QUANTITY)
    
    (map-set recipients
      { recipient-id: recipient-id }
      {
        name: name,
        contact-person: contact-person,
        address: address,
        recipient-type: recipient-type,
        capacity: capacity,
        priority-level: priority-level,
        dietary-restrictions: dietary-restrictions,
        delivery-schedule: delivery-schedule,
        active: true,
        total-received: u0
      }
    )
    (var-set recipient-counter recipient-id)
    (ok recipient-id)
  )
)

;; Automated distribution allocation
(define-public (auto-allocate-harvest (harvest-id uint))
  (let (
    (harvest (unwrap! (map-get? harvests { harvest-id: harvest-id }) ERR-NOT-FOUND))
    (garden (unwrap! (map-get? distribution-gardens { garden-id: (get garden-id harvest) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status harvest) STATUS-HARVESTED) ERR-INVALID-STATUS)
    (asserts! (> (get remaining-quantity harvest) u0) ERR-INSUFFICIENT-HARVEST)
    (asserts! (not (is-harvest-expired harvest-id)) ERR-INVALID-STATUS)
    
    ;; Simple allocation algorithm - prioritize food banks and community kitchens
    ;; In a full implementation, this would be more sophisticated
    (let (
      (quantity-to-allocate (get remaining-quantity harvest))
      (half-quantity (/ quantity-to-allocate u2))
    )
      ;; Allocate 50% to food banks (recipient-id 1), 50% to community kitchens (recipient-id 2)
      (asserts! (allocate-harvest-to-recipient harvest-id u1 half-quantity) ERR-DELIVERY-FAILED)
      (asserts! (allocate-harvest-to-recipient harvest-id u2 (- quantity-to-allocate half-quantity)) ERR-DELIVERY-FAILED)
      (ok true)
    )
  )
)

;; Manual distribution allocation
(define-public (allocate-to-recipient (harvest-id uint) (recipient-id uint) (quantity uint))
  (let (
    (harvest (unwrap! (map-get? harvests { harvest-id: harvest-id }) ERR-NOT-FOUND))
    (garden (unwrap! (map-get? distribution-gardens { garden-id: (get garden-id harvest) }) ERR-NOT-FOUND))
    (recipient (unwrap! (map-get? recipients { recipient-id: recipient-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= quantity (get remaining-quantity harvest)) ERR-INSUFFICIENT-HARVEST)
    (asserts! (get active recipient) ERR-INVALID-RECIPIENT)
    (asserts! (not (is-harvest-expired harvest-id)) ERR-INVALID-STATUS)
    
    (asserts! (allocate-harvest-to-recipient harvest-id recipient-id quantity) ERR-DELIVERY-FAILED)
    (ok true)
  )
)

;; Delivery management
(define-public (update-delivery-status (distribution-id uint) (status uint) (notes (string-ascii 256)))
  (let (
    (distribution (unwrap! (map-get? distributions { distribution-id: distribution-id }) ERR-NOT-FOUND))
    (harvest (unwrap! (map-get? harvests { harvest-id: (get harvest-id distribution) }) ERR-NOT-FOUND))
    (garden (unwrap! (map-get? distribution-gardens { garden-id: (get garden-id harvest) }) ERR-NOT-FOUND))
    (recipient (unwrap! (map-get? recipients { recipient-id: (get recipient-id distribution) }) ERR-NOT-FOUND))
  )
    (asserts! (or (is-eq (get owner garden) tx-sender)
                  (is-eq tx-sender CONTRACT-OWNER)) ERR-UNAUTHORIZED)
    (asserts! (is-valid-status status) ERR-INVALID-STATUS)
    
    (map-set distributions
      { distribution-id: distribution-id }
      (merge distribution {
        status: status,
        delivery-notes: notes,
        actual-delivery: (if (is-eq status STATUS-DELIVERED)
                           (var-get current-timestamp)
                           (get actual-delivery distribution))
      })
    )
    
    ;; Update recipient statistics if delivered
    (if (is-eq status STATUS-DELIVERED)
      (map-set recipients
        { recipient-id: (get recipient-id distribution) }
        (merge recipient {
          total-received: (+ (get total-received recipient) (get quantity distribution))
        }))
      true
    )
    
    (ok true)
  )
)

;; Volunteer management
(define-public (register-volunteer
                (name (string-ascii 64))
                (contact (string-ascii 64))
                (availability (string-ascii 128))
                (transport-capacity uint))
  (let (
    (volunteer-id (+ (var-get volunteer-counter) u1))
  )
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        name: name,
        contact: contact,
        availability: availability,
        transport-capacity: transport-capacity,
        active-deliveries: u0,
        total-deliveries: u0,
        rating: u5,
        active: true
      }
    )
    (var-set volunteer-counter volunteer-id)
    (ok volunteer-id)
  )
)

(define-public (assign-volunteer-to-delivery (distribution-id uint) (volunteer-id uint))
  (let (
    (distribution (unwrap! (map-get? distributions { distribution-id: distribution-id }) ERR-NOT-FOUND))
    (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (get active volunteer) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status distribution) STATUS-ALLOCATED) ERR-INVALID-STATUS)
    
    (map-set distributions
      { distribution-id: distribution-id }
      (merge distribution {
        volunteer-assigned: volunteer-id,
        status: STATUS-IN-TRANSIT
      })
    )
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer {
        active-deliveries: (+ (get active-deliveries volunteer) u1)
      })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-garden (garden-id uint))
  (map-get? distribution-gardens { garden-id: garden-id })
)

(define-read-only (get-harvest (harvest-id uint))
  (map-get? harvests { harvest-id: harvest-id })
)

(define-read-only (get-recipient (recipient-id uint))
  (map-get? recipients { recipient-id: recipient-id })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-nutritional-impact (recipient-id uint) (period uint))
  (map-get? nutritional-impact { recipient-id: recipient-id, period: period })
)

(define-public (set-current-timestamp (timestamp uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set current-timestamp timestamp)
    (ok true)
  )
)
