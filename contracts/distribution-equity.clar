;; title: distribution-equity
;; version: 1.0.0
;; summary: Ensure equitable access to locally produced food
;; description: Smart contract for fair food distribution and community food security

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1000))
(define-constant ERR_NOT_FOUND (err u1001))
(define-constant ERR_INVALID_INPUT (err u1002))
(define-constant ERR_INSUFFICIENT_SUPPLY (err u1003))
(define-constant ERR_ALLOCATION_EXCEEDED (err u1004))

;; data vars
(define-data-var next-distribution-id uint u1)
(define-data-var total-food-distributed uint u0)
(define-data-var community-served uint u0)

;; data maps
;; Food production tracking
(define-map food-production
    {producer: principal, crop-type: (string-ascii 50), season: uint}
    {
        quantity-produced: uint,
        quality-grade: (string-ascii 20), ;; "premium", "standard", "utility"
        harvest-date: uint,
        organic-certified: bool,
        available-for-distribution: uint,
        reserved-for-producer: uint,
        price-per-unit: uint
    }
)

;; Community needs assessment
(define-map community-needs
    {household: principal, period: uint}
    {
        household-size: uint,
        dietary-restrictions: (list 5 (string-ascii 50)),
        food-preferences: (list 10 (string-ascii 50)),
        income-level: uint, ;; 1-5 scale for subsidy eligibility
        access-limitations: (string-ascii 200),
        priority-score: uint ;; Higher score = higher need
    }
)

;; Distribution events
(define-map distribution-events
    uint ;; distribution-id
    {
        event-name: (string-ascii 100),
        distribution-date: uint,
        location: (string-ascii 100),
        coordinator: principal,
        available-items: (list 20 (string-ascii 50)),
        total-beneficiaries: uint,
        distribution-method: (string-ascii 50), ;; "first-come", "lottery", "needs-based"
        event-status: (string-ascii 20)
    }
)

;; Food allocations
(define-map food-allocations
    {distribution-id: uint, household: principal}
    {
        allocated-items: (list 10 {item: (string-ascii 50), quantity: uint}),
        pickup-status: (string-ascii 20), ;; "allocated", "picked-up", "missed"
        pickup-date: uint,
        substitutions-made: uint,
        satisfaction-score: uint
    }
)

;; Equity metrics
(define-map equity-metrics
    uint ;; period
    {
        households-served: uint,
        total-food-distributed: uint,
        average-allocation-per-household: uint,
        high-need-households-served: uint,
        food-waste-percentage: uint,
        accessibility-score: uint
    }
)

;; Food security indicators
(define-map food-security
    principal ;; household
    {
        food-secure-days: uint,
        nutritional-diversity-score: uint,
        emergency-food-assistance: uint,
        food-production-participation: bool,
        community-support-received: uint,
        self-sufficiency-level: uint ;; percentage
    }
)

;; Distribution points
(define-map distribution-points
    (string-ascii 100) ;; location-id
    {
        point-name: (string-ascii 100),
        address: (string-ascii 200),
        capacity: uint,
        accessibility-features: (list 5 (string-ascii 50)),
        operating-hours: (string-ascii 100),
        coordinator: principal,
        equipment-available: (list 10 (string-ascii 50))
    }
)

;; Surplus and waste tracking
(define-map surplus-management
    {crop-type: (string-ascii 50), period: uint}
    {
        total-produced: uint,
        total-distributed: uint,
        surplus-amount: uint,
        surplus-destinations: (list 5 (string-ascii 100)), ;; "compost", "food-bank", "preservation"
        waste-amount: uint,
        recovery-rate: uint ;; percentage of surplus recovered
    }
)

;; private functions
(define-private (calculate-priority-score (household-size uint) (income-level uint))
    (let (
        (size-factor (* household-size u10))
        (income-factor (- u60 (* income-level u10)))
    )
    (+ size-factor income-factor))
)

(define-private (is-high-priority (priority-score uint))
    (>= priority-score u70)
)

;; public functions

;; Register food production
(define-public (register-food-production
    (crop-type (string-ascii 50))
    (season uint)
    (quantity-produced uint)
    (quality-grade (string-ascii 20))
    (organic-certified bool)
    (reserved-percentage uint)
    (price-per-unit uint)
)
    (let (
        (production-key {producer: tx-sender, crop-type: crop-type, season: season})
        (reserved-amount (/ (* quantity-produced reserved-percentage) u100))
        (available-amount (- quantity-produced reserved-amount))
    )
        (asserts! (> quantity-produced u0) ERR_INVALID_INPUT)
        (asserts! (and (>= reserved-percentage u0) (<= reserved-percentage u100)) ERR_INVALID_INPUT)
        
        (map-set food-production production-key {
            quantity-produced: quantity-produced,
            quality-grade: quality-grade,
            harvest-date: block-height,
            organic-certified: organic-certified,
            available-for-distribution: available-amount,
            reserved-for-producer: reserved-amount,
            price-per-unit: price-per-unit
        })
        
        (ok available-amount)
    )
)

;; Register household needs
(define-public (register-household-needs
    (period uint)
    (household-size uint)
    (dietary-restrictions (list 5 (string-ascii 50)))
    (food-preferences (list 10 (string-ascii 50)))
    (income-level uint)
    (access-limitations (string-ascii 200))
)
    (let (
        (needs-key {household: tx-sender, period: period})
        (priority-score (calculate-priority-score household-size income-level))
    )
        (asserts! (> household-size u0) ERR_INVALID_INPUT)
        (asserts! (and (>= income-level u1) (<= income-level u5)) ERR_INVALID_INPUT)
        
        (map-set community-needs needs-key {
            household-size: household-size,
            dietary-restrictions: dietary-restrictions,
            food-preferences: food-preferences,
            income-level: income-level,
            access-limitations: access-limitations,
            priority-score: priority-score
        })
        
        (ok priority-score)
    )
)

;; Create distribution event
(define-public (create-distribution-event
    (event-name (string-ascii 100))
    (distribution-date uint)
    (location (string-ascii 100))
    (available-items (list 20 (string-ascii 50)))
    (distribution-method (string-ascii 50))
)
    (let (
        (distribution-id (var-get next-distribution-id))
    )
        (asserts! (> (len event-name) u0) ERR_INVALID_INPUT)
        (asserts! (> distribution-date block-height) ERR_INVALID_INPUT)
        
        (map-set distribution-events distribution-id {
            event-name: event-name,
            distribution-date: distribution-date,
            location: location,
            coordinator: tx-sender,
            available-items: available-items,
            total-beneficiaries: u0,
            distribution-method: distribution-method,
            event-status: "planned"
        })
        
        (var-set next-distribution-id (+ distribution-id u1))
        (ok distribution-id)
    )
)

;; Allocate food to household
(define-public (allocate-food
    (distribution-id uint)
    (household principal)
    (allocated-items (list 10 {item: (string-ascii 50), quantity: uint}))
)
    (let (
        (allocation-key {distribution-id: distribution-id, household: household})
        (event-data (unwrap! (map-get? distribution-events distribution-id) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get coordinator event-data)) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? food-allocations allocation-key)) ERR_ALLOCATION_EXCEEDED)
        
        (map-set food-allocations allocation-key {
            allocated-items: allocated-items,
            pickup-status: "allocated",
            pickup-date: u0,
            substitutions-made: u0,
            satisfaction-score: u0
        })
        
        ;; Update event beneficiaries count
        (map-set distribution-events distribution-id 
                (merge event-data {total-beneficiaries: (+ (get total-beneficiaries event-data) u1)}))
        
        (ok true)
    )
)

;; Confirm food pickup
(define-public (confirm-food-pickup
    (distribution-id uint)
    (satisfaction-score uint)
)
    (let (
        (allocation-key {distribution-id: distribution-id, household: tx-sender})
        (allocation-data (unwrap! (map-get? food-allocations allocation-key) ERR_NOT_FOUND))
    )
        (asserts! (is-eq (get pickup-status allocation-data) "allocated") ERR_INVALID_INPUT)
        (asserts! (and (>= satisfaction-score u1) (<= satisfaction-score u5)) ERR_INVALID_INPUT)
        
        (map-set food-allocations allocation-key 
                (merge allocation-data {
                    pickup-status: "picked-up",
                    pickup-date: block-height,
                    satisfaction-score: satisfaction-score
                }))
        
        ;; Update total food distributed
        (var-set total-food-distributed (+ (var-get total-food-distributed) u1))
        
        (ok true)
    )
)

;; Create distribution point
(define-public (create-distribution-point
    (location-id (string-ascii 100))
    (point-name (string-ascii 100))
    (address (string-ascii 200))
    (capacity uint)
    (accessibility-features (list 5 (string-ascii 50)))
    (operating-hours (string-ascii 100))
)
    (begin
        (asserts! (> (len point-name) u0) ERR_INVALID_INPUT)
        (asserts! (> capacity u0) ERR_INVALID_INPUT)
        
        (map-set distribution-points location-id {
            point-name: point-name,
            address: address,
            capacity: capacity,
            accessibility-features: accessibility-features,
            operating-hours: operating-hours,
            coordinator: tx-sender,
            equipment-available: (list)
        })
        
        (ok true)
    )
)

;; Update food security status
(define-public (update-food-security
    (food-secure-days uint)
    (nutritional-diversity-score uint)
    (emergency-assistance uint)
    (production-participation bool)
)
    (let (
        (self-sufficiency (if production-participation u25 u0))
    )
        (map-set food-security tx-sender {
            food-secure-days: food-secure-days,
            nutritional-diversity-score: nutritional-diversity-score,
            emergency-food-assistance: emergency-assistance,
            food-production-participation: production-participation,
            community-support-received: u0,
            self-sufficiency-level: self-sufficiency
        })
        
        (ok true)
    )
)

;; read only functions

(define-read-only (get-food-production (producer principal) (crop-type (string-ascii 50)) (season uint))
    (map-get? food-production {producer: producer, crop-type: crop-type, season: season})
)

(define-read-only (get-community-needs (household principal) (period uint))
    (map-get? community-needs {household: household, period: period})
)

(define-read-only (get-distribution-event (distribution-id uint))
    (map-get? distribution-events distribution-id)
)

(define-read-only (get-food-allocation (distribution-id uint) (household principal))
    (map-get? food-allocations {distribution-id: distribution-id, household: household})
)

(define-read-only (get-food-security (household principal))
    (map-get? food-security household)
)

(define-read-only (get-distribution-point (location-id (string-ascii 100)))
    (map-get? distribution-points location-id)
)

(define-read-only (get-total-food-distributed)
    (var-get total-food-distributed)
)

(define-read-only (get-community-served)
    (var-get community-served)
)
