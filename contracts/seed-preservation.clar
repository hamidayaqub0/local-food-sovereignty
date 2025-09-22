;; title: seed-preservation
;; version: 1.0.0
;; summary: Preserve heritage seeds and maintain genetic diversity
;; description: Smart contract for community seed library and genetic conservation

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u900))
(define-constant ERR_NOT_FOUND (err u901))
(define-constant ERR_INVALID_INPUT (err u902))
(define-constant ERR_ALREADY_EXISTS (err u903))

;; data vars
(define-data-var next-seed-id uint u1)
(define-data-var total-varieties uint u0)
(define-data-var total-seeds-preserved uint u0)

;; data maps
;; Heritage seed varieties
(define-map seed-varieties
    uint ;; seed-id
    {
        variety-name: (string-ascii 100),
        species: (string-ascii 50),
        origin-location: (string-ascii 100),
        genetic-traits: (list 5 (string-ascii 50)),
        preservation-status: (string-ascii 20), ;; "active", "endangered", "extinct"
        custodian: principal,
        seeds-available: uint,
        last-harvest: uint,
        viability-rate: uint, ;; percentage
        cultural-significance: (string-ascii 300)
    }
)

;; Seed sharing network
(define-map seed-exchanges
    {seed-id: uint, exchanger: principal}
    {
        quantity-shared: uint,
        exchange-date: uint,
        recipient: principal,
        growing-conditions: (string-ascii 200),
        success-rate: uint,
        notes: (string-ascii 300)
    }
)

;; Community seed library
(define-map seed-library
    principal ;; librarian
    {
        library-name: (string-ascii 100),
        location: (string-ascii 100),
        varieties-maintained: (list 20 uint),
        total-exchanges: uint,
        community-served: uint,
        preservation-score: uint
    }
)

;; Growing success tracking
(define-map growing-records
    {grower: principal, seed-id: uint, season: uint}
    {
        planting-date: uint,
        harvest-date: uint,
        yield-quantity: uint,
        quality-rating: uint, ;; 1-5
        seeds-saved: uint,
        environmental-conditions: (string-ascii 150),
        pest-resistance: uint,
        adaptability-score: uint
    }
)

;; Genetic diversity tracking
(define-map diversity-metrics
    uint ;; period
    {
        total-active-varieties: uint,
        new-varieties-added: uint,
        varieties-lost: uint,
        genetic-diversity-index: uint,
        conservation-efforts: uint,
        community-participation: uint
    }
)

;; private functions
(define-private (is-valid-custodian (seed-id uint) (user principal))
    (let (
        (seed-data (map-get? seed-varieties seed-id))
    )
    (match seed-data
        variety (or (is-eq user CONTRACT_OWNER) (is-eq user (get custodian variety)))
        false))
)

;; public functions

;; Register heritage seed variety
(define-public (register-seed-variety
    (variety-name (string-ascii 100))
    (species (string-ascii 50))
    (origin-location (string-ascii 100))
    (genetic-traits (list 5 (string-ascii 50)))
    (seeds-available uint)
    (cultural-significance (string-ascii 300))
)
    (let (
        (seed-id (var-get next-seed-id))
    )
        (asserts! (> (len variety-name) u0) ERR_INVALID_INPUT)
        (asserts! (> seeds-available u0) ERR_INVALID_INPUT)
        
        (map-set seed-varieties seed-id {
            variety-name: variety-name,
            species: species,
            origin-location: origin-location,
            genetic-traits: genetic-traits,
            preservation-status: "active",
            custodian: tx-sender,
            seeds-available: seeds-available,
            last-harvest: block-height,
            viability-rate: u90, ;; Default high viability
            cultural-significance: cultural-significance
        })
        
        (var-set next-seed-id (+ seed-id u1))
        (var-set total-varieties (+ (var-get total-varieties) u1))
        (var-set total-seeds-preserved (+ (var-get total-seeds-preserved) seeds-available))
        
        (ok seed-id)
    )
)

;; Exchange seeds with community
(define-public (exchange-seeds
    (seed-id uint)
    (recipient principal)
    (quantity uint)
    (growing-conditions (string-ascii 200))
)
    (let (
        (seed-data (unwrap! (map-get? seed-varieties seed-id) ERR_NOT_FOUND))
        (exchange-key {seed-id: seed-id, exchanger: tx-sender})
    )
        (asserts! (is-valid-custodian seed-id tx-sender) ERR_UNAUTHORIZED)
        (asserts! (<= quantity (get seeds-available seed-data)) ERR_INVALID_INPUT)
        (asserts! (> quantity u0) ERR_INVALID_INPUT)
        
        ;; Record exchange
        (map-set seed-exchanges exchange-key {
            quantity-shared: quantity,
            exchange-date: block-height,
            recipient: recipient,
            growing-conditions: growing-conditions,
            success-rate: u0, ;; To be updated later
            notes: ""
        })
        
        ;; Update seed availability
        (map-set seed-varieties seed-id 
                (merge seed-data {seeds-available: (- (get seeds-available seed-data) quantity)}))
        
        (ok true)
    )
)

;; Record growing success
(define-public (record-growing-success
    (seed-id uint)
    (season uint)
    (harvest-date uint)
    (yield-quantity uint)
    (quality-rating uint)
    (seeds-saved uint)
)
    (let (
        (record-key {grower: tx-sender, seed-id: seed-id, season: season})
    )
        (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR_INVALID_INPUT)
        (asserts! (> harvest-date block-height) ERR_INVALID_INPUT)
        
        (map-set growing-records record-key {
            planting-date: block-height,
            harvest-date: harvest-date,
            yield-quantity: yield-quantity,
            quality-rating: quality-rating,
            seeds-saved: seeds-saved,
            environmental-conditions: "",
            pest-resistance: u0,
            adaptability-score: quality-rating ;; Use quality as adaptability proxy
        })
        
        ;; Add saved seeds back to variety pool if high quality
        (if (>= quality-rating u4)
            (let (
                (seed-data (unwrap! (map-get? seed-varieties seed-id) ERR_NOT_FOUND))
            )
            (map-set seed-varieties seed-id 
                    (merge seed-data {
                        seeds-available: (+ (get seeds-available seed-data) seeds-saved),
                        last-harvest: harvest-date
                    })))
            false)
        
        (ok true)
    )
)

;; Create community seed library
(define-public (create-seed-library
    (library-name (string-ascii 100))
    (location (string-ascii 100))
    (varieties-maintained (list 20 uint))
)
    (begin
        (asserts! (> (len library-name) u0) ERR_INVALID_INPUT)
        (asserts! (is-none (map-get? seed-library tx-sender)) ERR_ALREADY_EXISTS)
        
        (map-set seed-library tx-sender {
            library-name: library-name,
            location: location,
            varieties-maintained: varieties-maintained,
            total-exchanges: u0,
            community-served: u0,
            preservation-score: u100
        })
        
        (ok true)
    )
)

;; Update preservation status
(define-public (update-preservation-status
    (seed-id uint)
    (new-status (string-ascii 20))
)
    (let (
        (seed-data (unwrap! (map-get? seed-varieties seed-id) ERR_NOT_FOUND))
    )
        (asserts! (is-valid-custodian seed-id tx-sender) ERR_UNAUTHORIZED)
        
        (map-set seed-varieties seed-id (merge seed-data {preservation-status: new-status}))
        (ok true)
    )
)

;; read only functions

(define-read-only (get-seed-variety (seed-id uint))
    (map-get? seed-varieties seed-id)
)

(define-read-only (get-seed-exchange (seed-id uint) (exchanger principal))
    (map-get? seed-exchanges {seed-id: seed-id, exchanger: exchanger})
)

(define-read-only (get-seed-library (librarian principal))
    (map-get? seed-library librarian)
)

(define-read-only (get-growing-record (grower principal) (seed-id uint) (season uint))
    (map-get? growing-records {grower: grower, seed-id: seed-id, season: season})
)

(define-read-only (get-total-varieties)
    (var-get total-varieties)
)

(define-read-only (get-total-seeds-preserved)
    (var-get total-seeds-preserved)
)
