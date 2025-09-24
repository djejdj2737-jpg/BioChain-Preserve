;; species-tracking-registry
;; Citizen science platform for species identification and population tracking with expert validation

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-SPECIES-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATA (err u102))
(define-constant ERR-ALREADY-VALIDATED (err u103))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u104))
(define-constant ERR-OBSERVATION-NOT-FOUND (err u105))
(define-constant MIN-VALIDATOR-REPUTATION u50)
(define-constant CONTRIBUTION-REWARD u10)
(define-constant VALIDATION-REWARD u5)

;; Data Variables
(define-data-var next-species-id uint u1)
(define-data-var next-observation-id uint u1)
(define-data-var total-species uint u0)
(define-data-var total-observations uint u0)

;; Data Maps
;; Species registry with comprehensive metadata
(define-map species-registry
  { species-id: uint }
  {
    scientific-name: (string-ascii 100),
    common-name: (string-ascii 100),
    conservation-status: (string-ascii 20),
    habitat-type: (string-ascii 50),
    population-estimate: uint,
    threat-level: uint,
    registered-by: principal,
    validated: bool,
    created-at: uint
  }
)

;; Citizen observations with location and validation data
(define-map citizen-observations
  { observation-id: uint }
  {
    species-id: uint,
    observer: principal,
    latitude: int,
    longitude: int,
    population-count: uint,
    confidence-score: uint,
    photo-hash: (string-ascii 64),
    notes: (string-ascii 500),
    timestamp: uint,
    validated: bool,
    validator: (optional principal),
    validation-score: uint
  }
)

;; Citizen scientist reputation and contribution tracking
(define-map citizen-scientists
  { scientist: principal }
  {
    reputation-score: uint,
    total-observations: uint,
    validated-observations: uint,
    total-validations: uint,
    rewards-earned: uint,
    expert-status: bool,
    registration-date: uint
  }
)

;; Species population tracking over time
(define-map species-population-data
  { species-id: uint, timestamp: uint }
  {
    total-population: uint,
    observation-count: uint,
    average-confidence: uint,
    location-diversity: uint
  }
)

;; Validation queue for expert review
(define-map validation-queue
  { queue-id: uint }
  {
    observation-id: uint,
    priority: uint,
    submitted-at: uint,
    assigned-validator: (optional principal)
  }
)

;; Private Functions

;; Calculate reputation score based on contributions and accuracy
(define-private (calculate-reputation-score (observations uint) (validated uint) (validations uint))
  (let
    (
      (accuracy-bonus (if (> observations u0) (/ (* validated u100) observations) u0))
      (validation-bonus (* validations u2))
      (base-score (+ observations validation-bonus))
    )
    (+ base-score accuracy-bonus)
  )
)

;; Check if user has sufficient reputation to validate
(define-private (can-validate (validator principal))
  (match (map-get? citizen-scientists { scientist: validator })
    scientist-data (>= (get reputation-score scientist-data) MIN-VALIDATOR-REPUTATION)
    false
  )
)

;; Update species population statistics
(define-private (update-population-stats (species-id uint) (new-count uint) (confidence uint))
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (existing-data (default-to
        { total-population: u0, observation-count: u0, average-confidence: u0, location-diversity: u0 }
        (map-get? species-population-data { species-id: species-id, timestamp: current-time })
      ))
      (new-total (+ (get total-population existing-data) new-count))
      (new-obs-count (+ (get observation-count existing-data) u1))
      (new-avg-confidence (/ (+ (* (get average-confidence existing-data) (get observation-count existing-data)) confidence) new-obs-count))
    )
    (map-set species-population-data
      { species-id: species-id, timestamp: current-time }
      {
        total-population: new-total,
        observation-count: new-obs-count,
        average-confidence: new-avg-confidence,
        location-diversity: (get location-diversity existing-data)
      }
    )
  )
)

;; Public Functions

;; Register a new species in the system
(define-public (register-species (scientific-name (string-ascii 100)) (common-name (string-ascii 100))
                                (conservation-status (string-ascii 20)) (habitat-type (string-ascii 50))
                                (initial-population uint) (threat-level uint))
  (let
    (
      (species-id (var-get next-species-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (> (len scientific-name) u0) ERR-INVALID-DATA)
    (asserts! (<= threat-level u5) ERR-INVALID-DATA)
    
    (map-set species-registry
      { species-id: species-id }
      {
        scientific-name: scientific-name,
        common-name: common-name,
        conservation-status: conservation-status,
        habitat-type: habitat-type,
        population-estimate: initial-population,
        threat-level: threat-level,
        registered-by: tx-sender,
        validated: false,
        created-at: current-time
      }
    )
    
    (var-set next-species-id (+ species-id u1))
    (var-set total-species (+ (var-get total-species) u1))
    (ok species-id)
  )
)

;; Register a citizen scientist
(define-public (register-citizen-scientist)
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (existing-scientist (map-get? citizen-scientists { scientist: tx-sender }))
    )
    (asserts! (is-none existing-scientist) ERR-INVALID-DATA)
    
    (map-set citizen-scientists
      { scientist: tx-sender }
      {
        reputation-score: u10,
        total-observations: u0,
        validated-observations: u0,
        total-validations: u0,
        rewards-earned: u0,
        expert-status: false,
        registration-date: current-time
      }
    )
    (ok true)
  )
)

;; Submit a species observation
(define-public (submit-observation (species-id uint) (latitude int) (longitude int)
                                  (population-count uint) (confidence-score uint)
                                  (photo-hash (string-ascii 64)) (notes (string-ascii 500)))
  (let
    (
      (observation-id (var-get next-observation-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (species-exists (is-some (map-get? species-registry { species-id: species-id })))
      (scientist-data (map-get? citizen-scientists { scientist: tx-sender }))
    )
    (asserts! species-exists ERR-SPECIES-NOT-FOUND)
    (asserts! (is-some scientist-data) ERR-UNAUTHORIZED)
    (asserts! (and (<= confidence-score u100) (> confidence-score u0)) ERR-INVALID-DATA)
    (asserts! (> population-count u0) ERR-INVALID-DATA)
    
    ;; Record the observation
    (map-set citizen-observations
      { observation-id: observation-id }
      {
        species-id: species-id,
        observer: tx-sender,
        latitude: latitude,
        longitude: longitude,
        population-count: population-count,
        confidence-score: confidence-score,
        photo-hash: photo-hash,
        notes: notes,
        timestamp: current-time,
        validated: false,
        validator: none,
        validation-score: u0
      }
    )
    
    ;; Update citizen scientist stats
    (let
      (
        (current-scientist (unwrap-panic scientist-data))
        (new-total-obs (+ (get total-observations current-scientist) u1))
        (new-reputation (calculate-reputation-score new-total-obs (get validated-observations current-scientist) (get total-validations current-scientist)))
      )
      (map-set citizen-scientists
        { scientist: tx-sender }
        (merge current-scientist {
          total-observations: new-total-obs,
          reputation-score: new-reputation
        })
      )
    )
    
    ;; Update population statistics
    (update-population-stats species-id population-count confidence-score)
    
    (var-set next-observation-id (+ observation-id u1))
    (var-set total-observations (+ (var-get total-observations) u1))
    (ok observation-id)
  )
)

;; Validate an observation (expert validation)
(define-public (validate-observation (observation-id uint) (validation-score uint))
  (let
    (
      (observation (unwrap! (map-get? citizen-observations { observation-id: observation-id }) ERR-OBSERVATION-NOT-FOUND))
      (validator-data (unwrap! (map-get? citizen-scientists { scientist: tx-sender }) ERR-UNAUTHORIZED))
    )
    (asserts! (can-validate tx-sender) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (not (get validated observation)) ERR-ALREADY-VALIDATED)
    (asserts! (<= validation-score u100) ERR-INVALID-DATA)
    
    ;; Update observation with validation
    (map-set citizen-observations
      { observation-id: observation-id }
      (merge observation {
        validated: true,
        validator: (some tx-sender),
        validation-score: validation-score
      })
    )
    
    ;; Update validator stats and reward
    (let
      (
        (new-validations (+ (get total-validations validator-data) u1))
        (new-rewards (+ (get rewards-earned validator-data) VALIDATION-REWARD))
        (new-reputation (calculate-reputation-score (get total-observations validator-data) (get validated-observations validator-data) new-validations))
      )
      (map-set citizen-scientists
        { scientist: tx-sender }
        (merge validator-data {
          total-validations: new-validations,
          rewards-earned: new-rewards,
          reputation-score: new-reputation
        })
      )
    )
    
    ;; Update observer stats if validation score is high
    (if (>= validation-score u70)
      (let
        (
          (observer (get observer observation))
          (observer-data (unwrap-panic (map-get? citizen-scientists { scientist: observer })))
          (new-validated-obs (+ (get validated-observations observer-data) u1))
          (new-observer-rewards (+ (get rewards-earned observer-data) CONTRIBUTION-REWARD))
          (new-observer-reputation (calculate-reputation-score (get total-observations observer-data) new-validated-obs (get total-validations observer-data)))
        )
        (map-set citizen-scientists
          { scientist: observer }
          (merge observer-data {
            validated-observations: new-validated-obs,
            rewards-earned: new-observer-rewards,
            reputation-score: new-observer-reputation
          })
        )
      )
      true
    )
    (ok true)
  )
)

;; Read-only functions for data retrieval

;; Get species information by ID
(define-read-only (get-species-info (species-id uint))
  (map-get? species-registry { species-id: species-id })
)

;; Get observation details
(define-read-only (get-observation (observation-id uint))
  (map-get? citizen-observations { observation-id: observation-id })
)

;; Get citizen scientist profile
(define-read-only (get-citizen-profile (scientist principal))
  (map-get? citizen-scientists { scientist: scientist })
)

;; Get species population data for a specific time
(define-read-only (get-species-population (species-id uint) (timestamp uint))
  (map-get? species-population-data { species-id: species-id, timestamp: timestamp })
)

;; Get total counts
(define-read-only (get-total-species)
  (var-get total-species)
)

(define-read-only (get-total-observations)
  (var-get total-observations)
)

