;; resource-sharing-network
;; Tool and equipment sharing system between community gardens with usage tracking and maintenance scheduling

;; constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-STATUS (err u203))
(define-constant ERR-RESOURCE-UNAVAILABLE (err u204))
(define-constant ERR-INVALID-BOOKING (err u205))
(define-constant ERR-BOOKING-EXPIRED (err u206))

(define-constant CONTRACT-OWNER tx-sender)

;; Resource categories
(define-constant CATEGORY-TOOLS u1)
(define-constant CATEGORY-EQUIPMENT u2)
(define-constant CATEGORY-SEEDS u3)
(define-constant CATEGORY-MATERIALS u4)

;; Resource status
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-BORROWED u2)
(define-constant STATUS-MAINTENANCE u3)
(define-constant STATUS-RETIRED u4)

;; Booking status
(define-constant BOOKING-PENDING u1)
(define-constant BOOKING-CONFIRMED u2)
(define-constant BOOKING-ACTIVE u3)
(define-constant BOOKING-COMPLETED u4)
(define-constant BOOKING-CANCELLED u5)

;; data maps and vars

;; Garden registration for resource sharing
(define-map network-gardens
  { garden-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    location: (string-ascii 128),
    reputation-score: uint,
    active: bool
  }
)

;; Resource inventory
(define-map resources
  { resource-id: uint }
  {
    owner-garden-id: uint,
    name: (string-ascii 64),
    description: (string-ascii 256),
    category: uint,
    condition: (string-ascii 32),
    purchase-date: uint,
    last-maintenance: uint,
    next-maintenance: uint,
    usage-count: uint,
    status: uint,
    daily-rate: uint,
    security-deposit: uint
  }
)

;; Resource bookings
(define-map bookings
  { booking-id: uint }
  {
    resource-id: uint,
    borrower-garden-id: uint,
    start-date: uint,
    end-date: uint,
    actual-return-date: uint,
    status: uint,
    total-cost: uint,
    deposit-paid: uint,
    notes: (string-ascii 256)
  }
)

;; Maintenance schedules
(define-map maintenance-schedules
  { resource-id: uint, maintenance-id: uint }
  {
    scheduled-date: uint,
    maintenance-type: (string-ascii 64),
    description: (string-ascii 256),
    cost-estimate: uint,
    assigned-to: uint,
    completed: bool,
    actual-cost: uint,
    completion-date: uint
  }
)

;; Usage tracking
(define-map usage-logs
  { resource-id: uint, usage-id: uint }
  {
    borrower-garden-id: uint,
    start-time: uint,
    end-time: uint,
    condition-before: (string-ascii 32),
    condition-after: (string-ascii 32),
    issues-reported: (string-ascii 256),
    rating: uint
  }
)

;; Resource sharing agreements
(define-map sharing-agreements
  { owner-garden-id: uint, borrower-garden-id: uint }
  {
    trust-level: uint,
    successful-transactions: uint,
    failed-transactions: uint,
    total-value-shared: uint,
    agreement-date: uint,
    active: bool
  }
)

;; Counter for unique IDs
(define-data-var resource-counter uint u0)
(define-data-var booking-counter uint u0)
(define-data-var maintenance-counter uint u0)
(define-data-var usage-counter uint u0)
(define-data-var garden-counter uint u0)

;; Current timestamp placeholder
(define-data-var current-timestamp uint u0)

;; private functions

(define-private (is-valid-category (category uint))
  (or (is-eq category CATEGORY-TOOLS)
      (is-eq category CATEGORY-EQUIPMENT)
      (is-eq category CATEGORY-SEEDS)
      (is-eq category CATEGORY-MATERIALS))
)

(define-private (is-valid-status (status uint))
  (or (is-eq status STATUS-AVAILABLE)
      (is-eq status STATUS-BORROWED)
      (is-eq status STATUS-MAINTENANCE)
      (is-eq status STATUS-RETIRED))
)

(define-private (is-valid-booking-status (status uint))
  (or (is-eq status BOOKING-PENDING)
      (is-eq status BOOKING-CONFIRMED)
      (is-eq status BOOKING-ACTIVE)
      (is-eq status BOOKING-COMPLETED)
      (is-eq status BOOKING-CANCELLED))
)

(define-private (calculate-rental-cost (daily-rate uint) (days uint))
  (* daily-rate days)
)

(define-private (calculate-days-between (start-date uint) (end-date uint))
  (if (> end-date start-date)
      (- end-date start-date)
      u1)
)

(define-private (is-resource-available (resource-id uint) (start-date uint) (end-date uint))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) false))
  )
    (and (is-eq (get status resource) STATUS-AVAILABLE)
         (>= start-date (var-get current-timestamp))
         (> end-date start-date))
  )
)

(define-private (update-reputation-score (garden-id uint) (positive bool) (impact uint))
  (let (
    (garden (unwrap! (map-get? network-gardens { garden-id: garden-id }) false))
    (current-score (get reputation-score garden))
    (new-score (if positive
                  (+ current-score impact)
                  (if (>= current-score impact)
                     (- current-score impact)
                     u0)))
  )
    (map-set network-gardens
      { garden-id: garden-id }
      (merge garden { reputation-score: new-score })
    )
    true
  )
)

;; public functions

;; Garden network management
(define-public (join-network (name (string-ascii 64)) (location (string-ascii 128)))
  (let (
    (garden-id (+ (var-get garden-counter) u1))
  )
    (map-set network-gardens
      { garden-id: garden-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        reputation-score: u100,
        active: true
      }
    )
    (var-set garden-counter garden-id)
    (ok garden-id)
  )
)

(define-public (update-garden-status (garden-id uint) (active bool))
  (let (
    (garden (unwrap! (map-get? network-gardens { garden-id: garden-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (map-set network-gardens
      { garden-id: garden-id }
      (merge garden { active: active })
    )
    (ok true)
  )
)

;; Resource management
(define-public (add-resource
                (owner-garden-id uint)
                (name (string-ascii 64))
                (description (string-ascii 256))
                (category uint)
                (condition (string-ascii 32))
                (daily-rate uint)
                (security-deposit uint))
  (let (
    (garden (unwrap! (map-get? network-gardens { garden-id: owner-garden-id }) ERR-NOT-FOUND))
    (resource-id (+ (var-get resource-counter) u1))
  )
    (asserts! (is-eq (get owner garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-valid-category category) ERR-INVALID-STATUS)
    
    (map-set resources
      { resource-id: resource-id }
      {
        owner-garden-id: owner-garden-id,
        name: name,
        description: description,
        category: category,
        condition: condition,
        purchase-date: (var-get current-timestamp),
        last-maintenance: (var-get current-timestamp),
        next-maintenance: (+ (var-get current-timestamp) u30), ;; 30 days from now
        usage-count: u0,
        status: STATUS-AVAILABLE,
        daily-rate: daily-rate,
        security-deposit: security-deposit
      }
    )
    (var-set resource-counter resource-id)
    (ok resource-id)
  )
)

(define-public (update-resource-status (resource-id uint) (status uint))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) ERR-NOT-FOUND))
    (owner-garden (unwrap! (map-get? network-gardens { garden-id: (get owner-garden-id resource) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner owner-garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-valid-status status) ERR-INVALID-STATUS)
    
    (map-set resources
      { resource-id: resource-id }
      (merge resource { status: status })
    )
    (ok true)
  )
)

;; Booking management
(define-public (create-booking
                (resource-id uint)
                (borrower-garden-id uint)
                (start-date uint)
                (end-date uint))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) ERR-NOT-FOUND))
    (borrower-garden (unwrap! (map-get? network-gardens { garden-id: borrower-garden-id }) ERR-NOT-FOUND))
    (booking-id (+ (var-get booking-counter) u1))
    (days (calculate-days-between start-date end-date))
    (total-cost (calculate-rental-cost (get daily-rate resource) days))
  )
    (asserts! (is-eq (get owner borrower-garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-resource-available resource-id start-date end-date) ERR-RESOURCE-UNAVAILABLE)
    (asserts! (not (is-eq (get owner-garden-id resource) borrower-garden-id)) ERR-INVALID-BOOKING)
    
    (map-set bookings
      { booking-id: booking-id }
      {
        resource-id: resource-id,
        borrower-garden-id: borrower-garden-id,
        start-date: start-date,
        end-date: end-date,
        actual-return-date: u0,
        status: BOOKING-PENDING,
        total-cost: total-cost,
        deposit-paid: u0,
        notes: ""
      }
    )
    (var-set booking-counter booking-id)
    (ok booking-id)
  )
)

(define-public (confirm-booking (booking-id uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND))
    (resource (unwrap! (map-get? resources { resource-id: (get resource-id booking) }) ERR-NOT-FOUND))
    (owner-garden (unwrap! (map-get? network-gardens { garden-id: (get owner-garden-id resource) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner owner-garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status booking) BOOKING-PENDING) ERR-INVALID-BOOKING)
    
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: BOOKING-CONFIRMED })
    )
    (ok true)
  )
)

(define-public (start-usage (booking-id uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND))
    (borrower-garden (unwrap! (map-get? network-gardens { garden-id: (get borrower-garden-id booking) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner borrower-garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status booking) BOOKING-CONFIRMED) ERR-INVALID-BOOKING)
    (asserts! (>= (var-get current-timestamp) (get start-date booking)) ERR-BOOKING-EXPIRED)
    
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: BOOKING-ACTIVE })
    )
    
    ;; Update resource status
    (map-set resources
      { resource-id: (get resource-id booking) }
      (merge (unwrap-panic (map-get? resources { resource-id: (get resource-id booking) }))
             { status: STATUS-BORROWED })
    )
    (ok true)
  )
)

(define-public (return-resource
                (booking-id uint)
                (condition-after (string-ascii 32))
                (issues-reported (string-ascii 256))
                (rating uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND))
    (borrower-garden (unwrap! (map-get? network-gardens { garden-id: (get borrower-garden-id booking) }) ERR-NOT-FOUND))
    (resource (unwrap! (map-get? resources { resource-id: (get resource-id booking) }) ERR-NOT-FOUND))
    (usage-id (+ (var-get usage-counter) u1))
  )
    (asserts! (is-eq (get owner borrower-garden) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status booking) BOOKING-ACTIVE) ERR-INVALID-BOOKING)
    (asserts! (<= rating u5) ERR-INVALID-STATUS)
    
    ;; Log usage
    (map-set usage-logs
      { resource-id: (get resource-id booking), usage-id: usage-id }
      {
        borrower-garden-id: (get borrower-garden-id booking),
        start-time: (get start-date booking),
        end-time: (var-get current-timestamp),
        condition-before: (get condition resource),
        condition-after: condition-after,
        issues-reported: issues-reported,
        rating: rating
      }
    )
    
    ;; Complete booking
    (map-set bookings
      { booking-id: booking-id }
      (merge booking {
        status: BOOKING-COMPLETED,
        actual-return-date: (var-get current-timestamp)
      })
    )
    
    ;; Update resource
    (map-set resources
      { resource-id: (get resource-id booking) }
      (merge resource {
        status: STATUS-AVAILABLE,
        condition: condition-after,
        usage-count: (+ (get usage-count resource) u1)
      })
    )
    
    (var-set usage-counter usage-id)
    
    ;; Update reputation scores
    (update-reputation-score (get borrower-garden-id booking) true u5)
    (update-reputation-score (get owner-garden-id resource) true u2)
    
    (ok true)
  )
)

;; Maintenance scheduling
(define-public (schedule-maintenance
                (resource-id uint)
                (scheduled-date uint)
                (maintenance-type (string-ascii 64))
                (description (string-ascii 256))
                (cost-estimate uint))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) ERR-NOT-FOUND))
    (owner-garden (unwrap! (map-get? network-gardens { garden-id: (get owner-garden-id resource) }) ERR-NOT-FOUND))
    (maintenance-id (+ (var-get maintenance-counter) u1))
  )
    (asserts! (is-eq (get owner owner-garden) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set maintenance-schedules
      { resource-id: resource-id, maintenance-id: maintenance-id }
      {
        scheduled-date: scheduled-date,
        maintenance-type: maintenance-type,
        description: description,
        cost-estimate: cost-estimate,
        assigned-to: (get owner-garden-id resource),
        completed: false,
        actual-cost: u0,
        completion-date: u0
      }
    )
    
    ;; Update resource maintenance schedule
    (map-set resources
      { resource-id: resource-id }
      (merge resource { next-maintenance: scheduled-date })
    )
    
    (var-set maintenance-counter maintenance-id)
    (ok maintenance-id)
  )
)

;; Read-only functions
(define-read-only (get-garden (garden-id uint))
  (map-get? network-gardens { garden-id: garden-id })
)

(define-read-only (get-resource (resource-id uint))
  (map-get? resources { resource-id: resource-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-maintenance-schedule (resource-id uint) (maintenance-id uint))
  (map-get? maintenance-schedules { resource-id: resource-id, maintenance-id: maintenance-id })
)

(define-read-only (get-usage-log (resource-id uint) (usage-id uint))
  (map-get? usage-logs { resource-id: resource-id, usage-id: usage-id })
)

(define-read-only (get-sharing-agreement (owner-garden-id uint) (borrower-garden-id uint))
  (map-get? sharing-agreements { owner-garden-id: owner-garden-id, borrower-garden-id: borrower-garden-id })
)

(define-public (set-current-timestamp (timestamp uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set current-timestamp timestamp)
    (ok true)
  )
)
