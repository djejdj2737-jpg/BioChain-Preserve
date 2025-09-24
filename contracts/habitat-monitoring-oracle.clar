;; habitat-monitoring-oracle
;; Satellite and IoT monitoring of protected habitats with deforestation and encroachment alerts

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-HABITAT-NOT-FOUND (err u201))
(define-constant ERR-INVALID-DATA (err u202))
(define-constant ERR-SENSOR-NOT-FOUND (err u203))
(define-constant ERR-ALREADY-ALERTED (err u204))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u205))
(define-constant DEFORESTATION-THRESHOLD u25)
(define-constant ENCROACHMENT-THRESHOLD u15)
(define-constant CRITICAL-ALERT-THRESHOLD u50)
(define-constant MIN-ORACLE-REPUTATION u75)
(define-constant MONITORING-REWARD u8)
(define-constant ALERT-RESPONSE-REWARD u15)

;; Data Variables
(define-data-var next-habitat-id uint u1)
(define-data-var next-sensor-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-habitats uint u0)
(define-data-var total-alerts uint u0)
(define-data-var total-active-sensors uint u0)

;; Data Maps
;; Protected habitat registry with location and conservation data
(define-map habitat-registry
  { habitat-id: uint }
  {
    name: (string-ascii 100),
    latitude: int,
    longitude: int,
    area-hectares: uint,
    habitat-type: (string-ascii 50),
    conservation-status: (string-ascii 30),
    biodiversity-index: uint,
    forest-coverage: uint,
    threat-level: uint,
    monitoring-status: bool,
    registered-by: principal,
    created-at: uint,
    last-updated: uint
  }
)

;; IoT sensors and satellite monitoring points
(define-map monitoring-sensors
  { sensor-id: uint }
  {
    habitat-id: uint,
    sensor-type: (string-ascii 30),
    latitude: int,
    longitude: int,
    installation-date: uint,
    last-reading: uint,
    operational-status: bool,
    data-frequency: uint,
    owner-operator: principal,
    maintenance-due: uint
  }
)

;; Environmental monitoring data from sensors
(define-map monitoring-data
  { sensor-id: uint, timestamp: uint }
  {
    temperature: int,
    humidity: uint,
    air-quality-index: uint,
    noise-level: uint,
    forest-density: uint,
    deforestation-rate: uint,
    encroachment-detected: bool,
    wildlife-activity: uint,
    data-hash: (string-ascii 64),
    verified: bool
  }
)

;; Alert system for environmental threats
(define-map environmental-alerts
  { alert-id: uint }
  {
    habitat-id: uint,
    sensor-id: uint,
    alert-type: (string-ascii 50),
    severity-level: uint,
    description: (string-ascii 500),
    coordinates: { latitude: int, longitude: int },
    threat-assessment: uint,
    response-required: bool,
    created-at: uint,
    resolved-at: (optional uint),
    responder: (optional principal),
    resolution-notes: (string-ascii 300)
  }
)

;; Oracle operators with verification authority
(define-map oracle-operators
  { operator: principal }
  {
    reputation-score: uint,
    total-readings: uint,
    verified-readings: uint,
    alerts-generated: uint,
    rewards-earned: uint,
    operator-type: (string-ascii 30),
    authorized-regions: (list 10 uint),
    registration-date: uint,
    active-status: bool
  }
)

;; Habitat monitoring statistics
(define-map habitat-monitoring-stats
  { habitat-id: uint, period: uint }
  {
    total-readings: uint,
    alerts-generated: uint,
    deforestation-events: uint,
    encroachment-events: uint,
    average-biodiversity: uint,
    conservation-score: uint,
    monitoring-quality: uint
  }
)

;; Satellite imagery verification system
(define-map satellite-data-verification
  { data-id: uint }
  {
    habitat-id: uint,
    imagery-hash: (string-ascii 64),
    capture-date: uint,
    analysis-results: (string-ascii 200),
    change-detection: bool,
    verification-status: bool,
    verified-by: (optional principal),
    confidence-score: uint
  }
)

;; Private Functions

;; Calculate environmental threat score
(define-private (calculate-threat-score (deforestation uint) (encroachment-detected bool) (biodiversity-decline uint))
  (let
    (
      (deforestation-score (* deforestation u2))
      (encroachment-score (if encroachment-detected u30 u0))
      (biodiversity-score biodiversity-decline)
      (total-score (+ (+ deforestation-score encroachment-score) biodiversity-score))
    )
    (if (> total-score u100) u100 total-score)
  )
)

;; Check if operator has sufficient reputation for verification
(define-private (can-verify-data (operator principal))
  (match (map-get? oracle-operators { operator: operator })
    operator-data (and 
                    (>= (get reputation-score operator-data) MIN-ORACLE-REPUTATION)
                    (get active-status operator-data))
    false
  )
)

;; Generate alert if thresholds exceeded
(define-private (check-alert-conditions (habitat-id uint) (sensor-id uint) (deforestation uint) (encroachment bool))
  (let
    (
      (alert-needed (or (>= deforestation DEFORESTATION-THRESHOLD) encroachment))
      (severity (if (>= deforestation CRITICAL-ALERT-THRESHOLD) u5 
                   (if (>= deforestation DEFORESTATION-THRESHOLD) u3 u1)))
    )
    (if alert-needed
      (let
        (
          (alert-id (var-get next-alert-id))
          (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
          (habitat-data (unwrap-panic (map-get? habitat-registry { habitat-id: habitat-id })))
        )
        (map-set environmental-alerts
          { alert-id: alert-id }
          {
            habitat-id: habitat-id,
            sensor-id: sensor-id,
            alert-type: (if encroachment "ENCROACHMENT" "DEFORESTATION"),
            severity-level: severity,
            description: "Automated alert from monitoring system",
            coordinates: { latitude: (get latitude habitat-data), longitude: (get longitude habitat-data) },
            threat-assessment: (calculate-threat-score deforestation encroachment u10),
            response-required: (>= severity u3),
            created-at: current-time,
            resolved-at: none,
            responder: none,
            resolution-notes: ""
          }
        )
        (var-set next-alert-id (+ alert-id u1))
        (var-set total-alerts (+ (var-get total-alerts) u1))
        (some alert-id)
      )
      none
    )
  )
)

;; Update habitat monitoring statistics
(define-private (update-monitoring-stats (habitat-id uint) (alert-generated bool) (deforestation-detected bool) (encroachment-detected bool))
  (let
    (
      (current-period (/ (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))) u86400))
      (existing-stats (default-to
        { total-readings: u0, alerts-generated: u0, deforestation-events: u0, encroachment-events: u0, average-biodiversity: u50, conservation-score: u75, monitoring-quality: u80 }
        (map-get? habitat-monitoring-stats { habitat-id: habitat-id, period: current-period })
      ))
      (new-readings (+ (get total-readings existing-stats) u1))
      (new-alerts (+ (get alerts-generated existing-stats) (if alert-generated u1 u0)))
      (new-deforestation (+ (get deforestation-events existing-stats) (if deforestation-detected u1 u0)))
      (new-encroachment (+ (get encroachment-events existing-stats) (if encroachment-detected u1 u0)))
    )
    (map-set habitat-monitoring-stats
      { habitat-id: habitat-id, period: current-period }
      (merge existing-stats {
        total-readings: new-readings,
        alerts-generated: new-alerts,
        deforestation-events: new-deforestation,
        encroachment-events: new-encroachment
      })
    )
  )
)

;; Public Functions

;; Register a new protected habitat
(define-public (register-habitat (name (string-ascii 100)) (latitude int) (longitude int)
                                (area-hectares uint) (habitat-type (string-ascii 50))
                                (conservation-status (string-ascii 30)) (biodiversity-index uint))
  (let
    (
      (habitat-id (var-get next-habitat-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (> (len name) u0) ERR-INVALID-DATA)
    (asserts! (<= biodiversity-index u100) ERR-INVALID-DATA)
    (asserts! (> area-hectares u0) ERR-INVALID-DATA)
    
    (map-set habitat-registry
      { habitat-id: habitat-id }
      {
        name: name,
        latitude: latitude,
        longitude: longitude,
        area-hectares: area-hectares,
        habitat-type: habitat-type,
        conservation-status: conservation-status,
        biodiversity-index: biodiversity-index,
        forest-coverage: u100,
        threat-level: u0,
        monitoring-status: false,
        registered-by: tx-sender,
        created-at: current-time,
        last-updated: current-time
      }
    )
    
    (var-set next-habitat-id (+ habitat-id u1))
    (var-set total-habitats (+ (var-get total-habitats) u1))
    (ok habitat-id)
  )
)

;; Register oracle operator
(define-public (register-oracle-operator (operator-type (string-ascii 30)))
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (existing-operator (map-get? oracle-operators { operator: tx-sender }))
    )
    (asserts! (is-none existing-operator) ERR-INVALID-DATA)
    
    (map-set oracle-operators
      { operator: tx-sender }
      {
        reputation-score: u25,
        total-readings: u0,
        verified-readings: u0,
        alerts-generated: u0,
        rewards-earned: u0,
        operator-type: operator-type,
        authorized-regions: (list),
        registration-date: current-time,
        active-status: true
      }
    )
    (ok true)
  )
)

;; Install monitoring sensor
(define-public (install-sensor (habitat-id uint) (sensor-type (string-ascii 30))
                              (latitude int) (longitude int) (data-frequency uint))
  (let
    (
      (sensor-id (var-get next-sensor-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (habitat-exists (is-some (map-get? habitat-registry { habitat-id: habitat-id })))
      (operator-data (map-get? oracle-operators { operator: tx-sender }))
    )
    (asserts! habitat-exists ERR-HABITAT-NOT-FOUND)
    (asserts! (is-some operator-data) ERR-UNAUTHORIZED)
    (asserts! (and (> data-frequency u0) (<= data-frequency u86400)) ERR-INVALID-DATA)
    
    (map-set monitoring-sensors
      { sensor-id: sensor-id }
      {
        habitat-id: habitat-id,
        sensor-type: sensor-type,
        latitude: latitude,
        longitude: longitude,
        installation-date: current-time,
        last-reading: current-time,
        operational-status: true,
        data-frequency: data-frequency,
        owner-operator: tx-sender,
        maintenance-due: (+ current-time u2592000)
      }
    )
    
    (var-set next-sensor-id (+ sensor-id u1))
    (var-set total-active-sensors (+ (var-get total-active-sensors) u1))
    (ok sensor-id)
  )
)

;; Submit monitoring data from sensors
(define-public (submit-monitoring-data (sensor-id uint) (temperature int) (humidity uint)
                                      (air-quality-index uint) (noise-level uint) (forest-density uint)
                                      (deforestation-rate uint) (encroachment-detected bool)
                                      (wildlife-activity uint) (data-hash (string-ascii 64)))
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (sensor-data (unwrap! (map-get? monitoring-sensors { sensor-id: sensor-id }) ERR-SENSOR-NOT-FOUND))
      (operator-data (unwrap! (map-get? oracle-operators { operator: tx-sender }) ERR-UNAUTHORIZED))
      (habitat-id (get habitat-id sensor-data))
    )
    (asserts! (is-eq (get owner-operator sensor-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get operational-status sensor-data) ERR-INVALID-DATA)
    (asserts! (and (<= forest-density u100) (<= deforestation-rate u100)) ERR-INVALID-DATA)
    
    ;; Record monitoring data
    (map-set monitoring-data
      { sensor-id: sensor-id, timestamp: current-time }
      {
        temperature: temperature,
        humidity: humidity,
        air-quality-index: air-quality-index,
        noise-level: noise-level,
        forest-density: forest-density,
        deforestation-rate: deforestation-rate,
        encroachment-detected: encroachment-detected,
        wildlife-activity: wildlife-activity,
        data-hash: data-hash,
        verified: false
      }
    )
    
    ;; Check for alert conditions
    (let
      (
        (alert-id (check-alert-conditions habitat-id sensor-id deforestation-rate encroachment-detected))
        (alert-generated (is-some alert-id))
      )
      ;; Update statistics
      (update-monitoring-stats habitat-id alert-generated (> deforestation-rate u0) encroachment-detected)
      
      ;; Update operator stats and reward
      (let
        (
          (new-readings (+ (get total-readings operator-data) u1))
          (new-alerts (+ (get alerts-generated operator-data) (if alert-generated u1 u0)))
          (new-rewards (+ (get rewards-earned operator-data) MONITORING-REWARD))
          (new-reputation (+ (get reputation-score operator-data) u1))
        )
        (map-set oracle-operators
          { operator: tx-sender }
          (merge operator-data {
            total-readings: new-readings,
            alerts-generated: new-alerts,
            rewards-earned: new-rewards,
            reputation-score: new-reputation
          })
        )
      )
      
      ;; Update sensor last reading
      (map-set monitoring-sensors
        { sensor-id: sensor-id }
        (merge sensor-data { last-reading: current-time })
      )
      
      (ok { data-recorded: true, alert-generated: alert-generated, alert-id: alert-id })
    )
  )
)

;; Verify monitoring data (expert validation)
(define-public (verify-monitoring-data (sensor-id uint) (timestamp uint) (verification-approved bool))
  (let
    (
      (data-entry (unwrap! (map-get? monitoring-data { sensor-id: sensor-id, timestamp: timestamp }) ERR-INVALID-DATA))
      (verifier-data (unwrap! (map-get? oracle-operators { operator: tx-sender }) ERR-UNAUTHORIZED))
    )
    (asserts! (can-verify-data tx-sender) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (not (get verified data-entry)) ERR-ALREADY-ALERTED)
    
    ;; Update data verification status
    (map-set monitoring-data
      { sensor-id: sensor-id, timestamp: timestamp }
      (merge data-entry { verified: verification-approved })
    )
    
    ;; Update verifier stats if approved
    (if verification-approved
      (let
        (
          (new-verified (+ (get verified-readings verifier-data) u1))
          (new-reputation (+ (get reputation-score verifier-data) u2))
        )
        (map-set oracle-operators
          { operator: tx-sender }
          (merge verifier-data {
            verified-readings: new-verified,
            reputation-score: new-reputation
          })
        )
      )
      true
    )
    (ok verification-approved)
  )
)

;; Respond to environmental alert
(define-public (respond-to-alert (alert-id uint) (resolution-notes (string-ascii 300)))
  (let
    (
      (alert-data (unwrap! (map-get? environmental-alerts { alert-id: alert-id }) ERR-INVALID-DATA))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (responder-data (map-get? oracle-operators { operator: tx-sender }))
    )
    (asserts! (get response-required alert-data) ERR-INVALID-DATA)
    (asserts! (is-none (get resolved-at alert-data)) ERR-ALREADY-ALERTED)
    (asserts! (is-some responder-data) ERR-UNAUTHORIZED)
    
    ;; Update alert with resolution
    (map-set environmental-alerts
      { alert-id: alert-id }
      (merge alert-data {
        resolved-at: (some current-time),
        responder: (some tx-sender),
        resolution-notes: resolution-notes
      })
    )
    
    ;; Reward responder
    (let
      (
        (current-responder (unwrap-panic responder-data))
        (new-rewards (+ (get rewards-earned current-responder) ALERT-RESPONSE-REWARD))
        (new-reputation (+ (get reputation-score current-responder) u5))
      )
      (map-set oracle-operators
        { operator: tx-sender }
        (merge current-responder {
          rewards-earned: new-rewards,
          reputation-score: new-reputation
        })
      )
    )
    (ok true)
  )
)

;; Read-only functions for data retrieval

;; Get habitat information
(define-read-only (get-habitat-info (habitat-id uint))
  (map-get? habitat-registry { habitat-id: habitat-id })
)

;; Get sensor information
(define-read-only (get-sensor-info (sensor-id uint))
  (map-get? monitoring-sensors { sensor-id: sensor-id })
)

;; Get monitoring data
(define-read-only (get-monitoring-data (sensor-id uint) (timestamp uint))
  (map-get? monitoring-data { sensor-id: sensor-id, timestamp: timestamp })
)

;; Get alert information
(define-read-only (get-alert-info (alert-id uint))
  (map-get? environmental-alerts { alert-id: alert-id })
)

;; Get oracle operator profile
(define-read-only (get-operator-profile (operator principal))
  (map-get? oracle-operators { operator: operator })
)

;; Get habitat monitoring statistics
(define-read-only (get-habitat-stats (habitat-id uint) (period uint))
  (map-get? habitat-monitoring-stats { habitat-id: habitat-id, period: period })
)

;; Get total counts
(define-read-only (get-total-habitats)
  (var-get total-habitats)
)

(define-read-only (get-total-alerts)
  (var-get total-alerts)
)

(define-read-only (get-total-active-sensors)
  (var-get total-active-sensors)
)

