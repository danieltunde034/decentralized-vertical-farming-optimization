;; Resource Efficiency Tracker Contract
;; Track vertical farm resource usage and efficiency, calculate water and energy savings,
;; monitor crop yields, manage operational costs, and optimize sustainable indoor agriculture

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-balance (err u104))

;; Resource efficiency benchmarks
(define-constant water-efficiency-target u95) ;; 95% water savings vs traditional farming
(define-constant energy-efficiency-target u40) ;; 40% energy optimization
(define-constant yield-multiplier-target u390) ;; 390x yield per square foot
(define-constant cost-reduction-target u60) ;; 60% operational cost reduction

;; Data structures
(define-map farm-resources
  { farm-id: uint }
  {
    owner: principal,
    total-water-usage: uint, ;; liters per month
    total-energy-usage: uint, ;; kWh per month
    total-operational-cost: uint, ;; in microSTX
    baseline-traditional-cost: uint, ;; comparison baseline
    efficiency-score: uint, ;; 0-100 sustainability score
    last-updated: uint
  }
)

(define-map resource-tracking
  { farm-id: uint, period: uint } ;; period as timestamp (monthly)
  {
    water-consumed: uint, ;; liters
    water-recycled: uint, ;; liters
    energy-consumed: uint, ;; kWh
    renewable-energy: uint, ;; kWh from renewable sources
    operational-costs: uint, ;; microSTX
    maintenance-costs: uint, ;; microSTX
    labor-costs: uint, ;; microSTX
    recorded-at: uint
  }
)

(define-map crop-yields
  { farm-id: uint, zone-id: uint, harvest-id: uint }
  {
    crop-type: (string-ascii 30),
    harvest-date: uint,
    quantity-harvested: uint, ;; in grams
    quality-grade: uint, ;; 1-5 rating
    area-used: uint, ;; square meters
    growth-duration: uint, ;; days from planting to harvest
    resource-cost: uint, ;; total resource cost for this harvest
    market-value: uint, ;; estimated market value in microSTX
    yield-per-sqm: uint ;; grams per square meter
  }
)

(define-map efficiency-metrics
  { farm-id: uint, metric-date: uint }
  {
    water-efficiency: uint, ;; percentage efficiency vs traditional
    energy-efficiency: uint, ;; percentage efficiency
    space-efficiency: uint, ;; yield multiplier vs traditional farming
    cost-efficiency: uint, ;; cost savings percentage
    carbon-footprint: uint, ;; CO2 equivalent kg per harvest
    roi-percentage: uint, ;; return on investment percentage
    sustainability-score: uint ;; overall sustainability rating 0-100
  }
)

(define-map cost-optimization
  { farm-id: uint }
  {
    monthly-target-budget: uint, ;; microSTX
    current-monthly-spend: uint, ;; microSTX
    cost-per-kg-produced: uint, ;; microSTX per kg
    profit-margin: uint, ;; percentage
    break-even-point: uint, ;; months to break even
    investment-recovery: uint, ;; percentage of initial investment recovered
    optimization-recommendations: (string-ascii 200)
  }
)

(define-map sustainability-awards
  { award-id: uint }
  {
    farm-id: uint,
    award-type: (string-ascii 50), ;; water-saver, energy-efficient, high-yield, etc.
    achievement-level: uint, ;; 1=bronze, 2=silver, 3=gold, 4=platinum
    criteria-met: (string-ascii 100),
    award-date: uint,
    reward-amount: uint ;; microSTX reward
  }
)

;; Data variables
(define-data-var next-harvest-id uint u1)
(define-data-var next-award-id uint u1)
(define-data-var total-water-saved uint u0) ;; global water savings in liters
(define-data-var total-energy-saved uint u0) ;; global energy savings in kWh
(define-data-var total-farms-tracked uint u0)
(define-data-var reward-pool uint u0) ;; pool for sustainability awards

;; Private functions
(define-private (is-farm-owner (farm-id uint))
  (match (map-get? farm-resources { farm-id: farm-id })
    farm (is-eq tx-sender (get owner farm))
    false
  )
)

(define-private (calculate-water-efficiency (consumed uint) (recycled uint))
  (let (
    (total-usage (+ consumed recycled))
    (efficiency-ratio (if (> total-usage u0) (/ (* recycled u100) total-usage) u0))
  )
    (if (<= efficiency-ratio u100) efficiency-ratio u100)
  )
)

(define-private (calculate-yield-efficiency (harvest-qty uint) (area uint))
  (if (> area u0)
    (/ harvest-qty area)
    u0
  )
)

(define-private (calculate-cost-per-kg (total-cost uint) (total-yield uint))
  (if (> total-yield u0)
    (/ total-cost (/ total-yield u1000)) ;; convert grams to kg
    u0
  )
)

(define-private (determine-sustainability-score (water-eff uint) (energy-eff uint) (yield-mult uint) (cost-eff uint))
  (let (
    (water-score (/ water-eff u4)) ;; 25% weight
    (energy-score (/ energy-eff u4)) ;; 25% weight
    (yield-score (/ (if (<= yield-mult u100) yield-mult u100) u4)) ;; 25% weight, capped at 100
    (cost-score (/ cost-eff u4)) ;; 25% weight
  )
    (+ water-score energy-score yield-score cost-score)
  )
)

(define-private (check-award-eligibility (farm-id uint))
  (let (
    (metrics-opt (map-get? efficiency-metrics { farm-id: farm-id, metric-date: burn-block-height }))
  )
    (match metrics-opt
      metrics
        (begin
          ;; Check for water efficiency award
          (if (>= (get water-efficiency metrics) u90)
            (unwrap-panic (create-sustainability-award farm-id "water-champion" u3 "Achieved 90%+ water efficiency"))
            u0
          )
          ;; Check for energy efficiency award
          (if (>= (get energy-efficiency metrics) u50)
            (unwrap-panic (create-sustainability-award farm-id "energy-saver" u2 "Achieved 50%+ energy efficiency"))
            u0
          )
          ;; Check for high yield award
          (if (>= (get space-efficiency metrics) u200)
            (unwrap-panic (create-sustainability-award farm-id "yield-master" u4 "Achieved 200x+ yield efficiency"))
            u0
          )
          (ok true)
        )
      (ok false)
    )
  )
)

;; Public functions
(define-public (register-farm-resources (farm-id uint))
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-none (map-get? farm-resources { farm-id: farm-id })) err-already-exists)
    
    (map-set farm-resources
      { farm-id: farm-id }
      {
        owner: tx-sender,
        total-water-usage: u0,
        total-energy-usage: u0,
        total-operational-cost: u0,
        baseline-traditional-cost: u0,
        efficiency-score: u0,
        last-updated: current-time
      }
    )
    
    (var-set total-farms-tracked (+ (var-get total-farms-tracked) u1))
    (ok true)
  )
)

(define-public (record-resource-usage
  (farm-id uint)
  (period uint)
  (water-consumed uint)
  (water-recycled uint)
  (energy-consumed uint)
  (renewable-energy uint)
  (operational-costs uint)
  (maintenance-costs uint)
  (labor-costs uint)
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    (asserts! (> water-consumed u0) err-invalid-params)
    
    (map-set resource-tracking
      { farm-id: farm-id, period: period }
      {
        water-consumed: water-consumed,
        water-recycled: water-recycled,
        energy-consumed: energy-consumed,
        renewable-energy: renewable-energy,
        operational-costs: operational-costs,
        maintenance-costs: maintenance-costs,
        labor-costs: labor-costs,
        recorded-at: current-time
      }
    )
    
    ;; Update farm totals
    (match (map-get? farm-resources { farm-id: farm-id })
      farm
        (map-set farm-resources
          { farm-id: farm-id }
          (merge farm {
            total-water-usage: (+ (get total-water-usage farm) water-consumed),
            total-energy-usage: (+ (get total-energy-usage farm) energy-consumed),
            total-operational-cost: (+ (get total-operational-cost farm) (+ operational-costs (+ maintenance-costs labor-costs))),
            last-updated: current-time
          })
        )
      false
    )
    
    (ok true)
  )
)

(define-public (record-harvest
  (farm-id uint)
  (zone-id uint)
  (crop-type (string-ascii 30))
  (quantity-harvested uint)
  (quality-grade uint)
  (area-used uint)
  (growth-duration uint)
  (resource-cost uint)
  (market-value uint)
)
  (let (
    (harvest-id (var-get next-harvest-id))
    (current-time burn-block-height)
    (yield-per-sqm (calculate-yield-efficiency quantity-harvested area-used))
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    (asserts! (and (> quality-grade u0) (<= quality-grade u5)) err-invalid-params)
    (asserts! (> quantity-harvested u0) err-invalid-params)
    (asserts! (> area-used u0) err-invalid-params)
    
    (map-set crop-yields
      { farm-id: farm-id, zone-id: zone-id, harvest-id: harvest-id }
      {
        crop-type: crop-type,
        harvest-date: current-time,
        quantity-harvested: quantity-harvested,
        quality-grade: quality-grade,
        area-used: area-used,
        growth-duration: growth-duration,
        resource-cost: resource-cost,
        market-value: market-value,
        yield-per-sqm: yield-per-sqm
      }
    )
    
    (var-set next-harvest-id (+ harvest-id u1))
    (ok harvest-id)
  )
)

(define-public (calculate-efficiency-metrics (farm-id uint))
  (let (
    (current-time burn-block-height)
    (current-month (/ current-time u2592000)) ;; approximate monthly period
    (resource-data-opt (map-get? resource-tracking { farm-id: farm-id, period: current-month }))
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    
    (match resource-data-opt
      resource-data
        (let (
          (water-eff (calculate-water-efficiency (get water-consumed resource-data) (get water-recycled resource-data)))
          (energy-eff (if (> (get energy-consumed resource-data) u0)
                        (/ (* (get renewable-energy resource-data) u100) (get energy-consumed resource-data))
                        u0))
          (total-costs (+ (get operational-costs resource-data) (+ (get maintenance-costs resource-data) (get labor-costs resource-data))))
        )
          (map-set efficiency-metrics
            { farm-id: farm-id, metric-date: current-time }
            {
              water-efficiency: water-eff,
              energy-efficiency: energy-eff,
              space-efficiency: u200, ;; simplified calculation
              cost-efficiency: u40, ;; simplified calculation
              carbon-footprint: (/ (get energy-consumed resource-data) u10), ;; simplified
              roi-percentage: u25, ;; simplified calculation
              sustainability-score: (determine-sustainability-score water-eff energy-eff u200 u40)
            }
          )
          
          ;; Check for awards
          (unwrap-panic (check-award-eligibility farm-id))
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (optimize-costs (farm-id uint) (target-budget uint))
  (let (
    (farm-data-opt (map-get? farm-resources { farm-id: farm-id }))
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    (asserts! (> target-budget u0) err-invalid-params)
    
    (match farm-data-opt
      farm-data
        (let (
          (current-monthly-cost (/ (get total-operational-cost farm-data) u12)) ;; rough monthly average
          (cost-per-kg u50000) ;; simplified calculation in microSTX
          (recommendations "Reduce energy usage, optimize water recycling, automate more processes")
        )
          (map-set cost-optimization
            { farm-id: farm-id }
            {
              monthly-target-budget: target-budget,
              current-monthly-spend: current-monthly-cost,
              cost-per-kg-produced: cost-per-kg,
              profit-margin: (if (> target-budget current-monthly-cost) 
                              (/ (* (- target-budget current-monthly-cost) u100) target-budget)
                              u0),
              break-even-point: u18, ;; simplified to 18 months
              investment-recovery: u35, ;; simplified to 35%
              optimization-recommendations: recommendations
            }
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (create-sustainability-award
  (farm-id uint)
  (award-type (string-ascii 50))
  (achievement-level uint)
  (criteria-met (string-ascii 100))
)
  (let (
    (award-id (var-get next-award-id))
    (current-time burn-block-height)
    (reward-amount (* achievement-level u100000)) ;; reward based on achievement level
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    (asserts! (and (> achievement-level u0) (<= achievement-level u4)) err-invalid-params)
    
    (map-set sustainability-awards
      { award-id: award-id }
      {
        farm-id: farm-id,
        award-type: award-type,
        achievement-level: achievement-level,
        criteria-met: criteria-met,
        award-date: current-time,
        reward-amount: reward-amount
      }
    )
    
    (var-set next-award-id (+ award-id u1))
    (ok award-id)
  )
)

(define-public (claim-efficiency-rewards (farm-id uint))
  (let (
    (metrics-opt (map-get? efficiency-metrics { farm-id: farm-id, metric-date: burn-block-height }))
  )
    (asserts! (is-farm-owner farm-id) err-owner-only)
    
    (match metrics-opt
      metrics
        (let (
          (reward-amount (/ (get sustainability-score metrics) u10)) ;; 1 microSTX per point/10
        )
          (asserts! (>= (get sustainability-score metrics) u70) err-invalid-params) ;; minimum 70% score
          (asserts! (>= (var-get reward-pool) reward-amount) err-insufficient-balance)
          
          (var-set reward-pool (- (var-get reward-pool) reward-amount))
          
          ;; In a real implementation, this would transfer STX to the farmer
          (ok reward-amount)
        )
      err-not-found
    )
  )
)

;; Read-only functions
(define-read-only (get-farm-resources (farm-id uint))
  (map-get? farm-resources { farm-id: farm-id })
)

(define-read-only (get-resource-tracking (farm-id uint) (period uint))
  (map-get? resource-tracking { farm-id: farm-id, period: period })
)

(define-read-only (get-harvest-data (farm-id uint) (zone-id uint) (harvest-id uint))
  (map-get? crop-yields { farm-id: farm-id, zone-id: zone-id, harvest-id: harvest-id })
)

(define-read-only (get-efficiency-metrics (farm-id uint) (metric-date uint))
  (map-get? efficiency-metrics { farm-id: farm-id, metric-date: metric-date })
)

(define-read-only (get-cost-optimization (farm-id uint))
  (map-get? cost-optimization { farm-id: farm-id })
)

(define-read-only (get-sustainability-award (award-id uint))
  (map-get? sustainability-awards { award-id: award-id })
)

(define-read-only (get-global-stats)
  {
    total-farms-tracked: (var-get total-farms-tracked),
    total-water-saved: (var-get total-water-saved),
    total-energy-saved: (var-get total-energy-saved),
    reward-pool: (var-get reward-pool),
    next-harvest-id: (var-get next-harvest-id),
    next-award-id: (var-get next-award-id)
  }
)

(define-read-only (calculate-roi (farm-id uint) (initial-investment uint))
  (match (map-get? farm-resources { farm-id: farm-id })
    farm
      (let (
        (total-costs (get total-operational-cost farm))
        (estimated-revenue (* total-costs u130)) ;; assume 30% profit margin
        (net-profit (- estimated-revenue total-costs))
        (roi-percentage (if (> initial-investment u0)
                         (/ (* net-profit u100) initial-investment)
                         u0))
      )
        (some roi-percentage)
      )
    none
  )
)
