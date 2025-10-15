;; Growing Environment Optimizer Contract
;; Optimizes vertical farming growing environments, controls LED lighting and climate systems,
;; manages nutrient delivery, tracks plant growth, and maximizes indoor agricultural productivity

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-balance (err u104))

;; Optimal ranges for different parameters
(define-constant min-temperature u18) ;; 18C
(define-constant max-temperature u28) ;; 28C
(define-constant min-humidity u40)    ;; 40%
(define-constant max-humidity u80)    ;; 80%
(define-constant min-co2 u400)        ;; 400 ppm
(define-constant max-co2 u1200)       ;; 1200 ppm
(define-constant min-ph u55)          ;; 5.5 pH
(define-constant max-ph u75)          ;; 7.5 pH

;; Data structures
(define-map farms 
  { farm-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    location: (string-ascii 100),
    total-area: uint, ;; in square meters
    active: bool,
    created-at: uint
  }
)

(define-map growing-zones
  { farm-id: uint, zone-id: uint }
  {
    crop-type: (string-ascii 30),
    planting-date: uint,
    growth-stage: uint, ;; 1=seedling, 2=vegetative, 3=flowering, 4=harvest
    target-yield: uint,
    area: uint, ;; square meters
    active: bool
  }
)

(define-map environmental-settings
  { farm-id: uint, zone-id: uint }
  {
    target-temperature: uint, ;; in Celsius
    target-humidity: uint,    ;; percentage
    target-co2: uint,         ;; ppm
    target-ph: uint,          ;; pH * 10
    light-intensity: uint,    ;; PPFD umol/m2/s
    light-spectrum: (string-ascii 20), ;; red/blue ratio
    nutrient-concentration: uint, ;; EC in uS/cm
    last-updated: uint
  }
)

(define-map sensor-readings
  { farm-id: uint, zone-id: uint, timestamp: uint }
  {
    temperature: uint,
    humidity: uint,
    co2-level: uint,
    ph-level: uint,
    light-level: uint,
    nutrient-level: uint,
    recorded-by: principal
  }
)

(define-map optimization-alerts
  { alert-id: uint }
  {
    farm-id: uint,
    zone-id: uint,
    alert-type: (string-ascii 30), ;; temperature, humidity, co2, ph, nutrients, lighting
    severity: uint, ;; 1=low, 2=medium, 3=high, 4=critical
    message: (string-ascii 200),
    resolved: bool,
    created-at: uint,
    resolved-at: (optional uint)
  }
)

;; Data variables
(define-data-var next-farm-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-farms uint u0)
(define-data-var optimization-fee uint u1000000) ;; 1 STX in microSTX

;; Private functions
(define-private (is-owner (farm-id uint))
  (match (map-get? farms { farm-id: farm-id })
    farm (is-eq tx-sender (get owner farm))
    false
  )
)

(define-private (is-valid-temperature (temp uint))
  (and (>= temp min-temperature) (<= temp max-temperature))
)

(define-private (is-valid-humidity (humidity uint))
  (and (>= humidity min-humidity) (<= humidity max-humidity))
)

(define-private (is-valid-co2 (co2 uint))
  (and (>= co2 min-co2) (<= co2 max-co2))
)

(define-private (is-valid-ph (ph uint))
  (and (>= ph min-ph) (<= ph max-ph))
)

(define-private (calculate-optimization-score (farm-id uint) (zone-id uint))
  (let (
    (settings-result (map-get? environmental-settings { farm-id: farm-id, zone-id: zone-id }))
    (current-time burn-block-height)
  )
    (match settings-result
      settings
        (let (
          (recent-reading (get-latest-sensor-reading farm-id zone-id))
        )
          (match recent-reading
            reading
              (let (
                (temp-score (calculate-parameter-score (get temperature reading) (get target-temperature settings) min-temperature max-temperature))
                (humidity-score (calculate-parameter-score (get humidity reading) (get target-humidity settings) min-humidity max-humidity))
                (co2-score (calculate-parameter-score (get co2-level reading) (get target-co2 settings) min-co2 max-co2))
                (ph-score (calculate-parameter-score (get ph-level reading) (get target-ph settings) min-ph max-ph))
              )
                (/ (+ temp-score humidity-score co2-score ph-score) u4)
              )
            u0
          )
        )
      u0
    )
  )
)

(define-private (calculate-parameter-score (actual uint) (target uint) (min-val uint) (max-val uint))
  (let (
    (deviation (if (> actual target) (- actual target) (- target actual)))
    (range (- max-val min-val))
    (max-deviation (/ range u2))
  )
    (if (<= deviation max-deviation)
      (- u100 (* deviation u100 (/ u1 max-deviation)))
      u0
    )
  )
)

(define-private (get-latest-sensor-reading (farm-id uint) (zone-id uint))
  (let (
    (current-time burn-block-height)
  )
    (map-get? sensor-readings { farm-id: farm-id, zone-id: zone-id, timestamp: current-time })
  )
)

;; Public functions
(define-public (create-farm (name (string-ascii 50)) (location (string-ascii 100)) (total-area uint))
  (let (
    (farm-id (var-get next-farm-id))
    (current-time burn-block-height)
  )
    (asserts! (> total-area u0) err-invalid-params)
    (asserts! (> (len name) u0) err-invalid-params)
    
    (map-set farms
      { farm-id: farm-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        total-area: total-area,
        active: true,
        created-at: current-time
      }
    )
    
    (var-set next-farm-id (+ farm-id u1))
    (var-set total-farms (+ (var-get total-farms) u1))
    
    (ok farm-id)
  )
)

(define-public (create-growing-zone 
  (farm-id uint) 
  (zone-id uint) 
  (crop-type (string-ascii 30)) 
  (area uint)
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-owner farm-id) err-owner-only)
    (asserts! (> area u0) err-invalid-params)
    (asserts! (> (len crop-type) u0) err-invalid-params)
    (asserts! (is-none (map-get? growing-zones { farm-id: farm-id, zone-id: zone-id })) err-already-exists)
    
    (map-set growing-zones
      { farm-id: farm-id, zone-id: zone-id }
      {
        crop-type: crop-type,
        planting-date: current-time,
        growth-stage: u1, ;; seedling
        target-yield: u0,
        area: area,
        active: true
      }
    )
    
    (ok true)
  )
)

(define-public (set-environmental-targets
  (farm-id uint)
  (zone-id uint)
  (temperature uint)
  (humidity uint)
  (co2 uint)
  (ph uint)
  (light-intensity uint)
  (light-spectrum (string-ascii 20))
  (nutrient-concentration uint)
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-owner farm-id) err-owner-only)
    (asserts! (is-some (map-get? growing-zones { farm-id: farm-id, zone-id: zone-id })) err-not-found)
    (asserts! (is-valid-temperature temperature) err-invalid-params)
    (asserts! (is-valid-humidity humidity) err-invalid-params)
    (asserts! (is-valid-co2 co2) err-invalid-params)
    (asserts! (is-valid-ph ph) err-invalid-params)
    
    (map-set environmental-settings
      { farm-id: farm-id, zone-id: zone-id }
      {
        target-temperature: temperature,
        target-humidity: humidity,
        target-co2: co2,
        target-ph: ph,
        light-intensity: light-intensity,
        light-spectrum: light-spectrum,
        nutrient-concentration: nutrient-concentration,
        last-updated: current-time
      }
    )
    
    (ok true)
  )
)

(define-public (record-sensor-data
  (farm-id uint)
  (zone-id uint)
  (temperature uint)
  (humidity uint)
  (co2-level uint)
  (ph-level uint)
  (light-level uint)
  (nutrient-level uint)
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-some (map-get? growing-zones { farm-id: farm-id, zone-id: zone-id })) err-not-found)
    
    (map-set sensor-readings
      { farm-id: farm-id, zone-id: zone-id, timestamp: current-time }
      {
        temperature: temperature,
        humidity: humidity,
        co2-level: co2-level,
        ph-level: ph-level,
        light-level: light-level,
        nutrient-level: nutrient-level,
        recorded-by: tx-sender
      }
    )
    
    ;; Automatically check for optimization opportunities
    (unwrap-panic (check-optimization-alerts farm-id zone-id))
    
    (ok true)
  )
)

(define-public (check-optimization-alerts (farm-id uint) (zone-id uint))
  (let (
    (settings-result (map-get? environmental-settings { farm-id: farm-id, zone-id: zone-id }))
    (current-time burn-block-height)
    (recent-reading (get-latest-sensor-reading farm-id zone-id))
  )
    (match settings-result
      settings
        (match recent-reading
          reading
            (begin
              ;; Check temperature
              (if (or (< (get temperature reading) (- (get target-temperature settings) u3))
                     (> (get temperature reading) (+ (get target-temperature settings) u3)))
                (unwrap-panic (create-alert farm-id zone-id "temperature" u2 "Temperature out of optimal range"))
                u0
              )
              
              ;; Check humidity
              (if (or (< (get humidity reading) (- (get target-humidity settings) u10))
                     (> (get humidity reading) (+ (get target-humidity settings) u10)))
                (unwrap-panic (create-alert farm-id zone-id "humidity" u2 "Humidity out of optimal range"))
                u0
              )
              
              ;; Check CO2
              (if (or (< (get co2-level reading) (- (get target-co2 settings) u100))
                     (> (get co2-level reading) (+ (get target-co2 settings) u100)))
                (unwrap-panic (create-alert farm-id zone-id "co2" u2 "CO2 level out of optimal range"))
                u0
              )
              
              (ok true)
            )
          (ok false)
        )
      (ok false)
    )
  )
)

(define-public (create-alert
  (farm-id uint)
  (zone-id uint)
  (alert-type (string-ascii 30))
  (severity uint)
  (message (string-ascii 200))
)
  (let (
    (alert-id (var-get next-alert-id))
    (current-time burn-block-height)
  )
    (asserts! (is-owner farm-id) err-owner-only)
    (asserts! (and (> severity u0) (<= severity u4)) err-invalid-params)
    
    (map-set optimization-alerts
      { alert-id: alert-id }
      {
        farm-id: farm-id,
        zone-id: zone-id,
        alert-type: alert-type,
        severity: severity,
        message: message,
        resolved: false,
        created-at: current-time,
        resolved-at: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

(define-public (update-growth-stage (farm-id uint) (zone-id uint) (new-stage uint))
  (let (
    (zone-result (map-get? growing-zones { farm-id: farm-id, zone-id: zone-id }))
  )
    (asserts! (is-owner farm-id) err-owner-only)
    (asserts! (and (> new-stage u0) (<= new-stage u4)) err-invalid-params)
    
    (match zone-result
      zone
        (begin
          (map-set growing-zones
            { farm-id: farm-id, zone-id: zone-id }
            (merge zone { growth-stage: new-stage })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

;; Read-only functions
(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-growing-zone (farm-id uint) (zone-id uint))
  (map-get? growing-zones { farm-id: farm-id, zone-id: zone-id })
)

(define-read-only (get-environmental-settings (farm-id uint) (zone-id uint))
  (map-get? environmental-settings { farm-id: farm-id, zone-id: zone-id })
)

(define-read-only (get-sensor-reading (farm-id uint) (zone-id uint) (timestamp uint))
  (map-get? sensor-readings { farm-id: farm-id, zone-id: zone-id, timestamp: timestamp })
)

(define-read-only (get-optimization-score (farm-id uint) (zone-id uint))
  (calculate-optimization-score farm-id zone-id)
)

(define-read-only (get-alert (alert-id uint))
  (map-get? optimization-alerts { alert-id: alert-id })
)

(define-read-only (get-contract-stats)
  {
    total-farms: (var-get total-farms),
    next-farm-id: (var-get next-farm-id),
    next-alert-id: (var-get next-alert-id),
    optimization-fee: (var-get optimization-fee)
  }
)
