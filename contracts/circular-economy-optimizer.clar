;; Circular Economy Optimizer Contract
;; Optimize circular economy practices and resource flows, track environmental impact,
;; calculate cost savings, measure sustainability metrics, and promote waste reduction

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-insufficient-permissions (err u203))
(define-constant err-calculation-error (err u204))
(define-constant err-invalid-period (err u205))

;; Data Variables
(define-data-var next-optimization-id uint u1)
(define-data-var next-impact-record-id uint u1)
(define-data-var next-flow-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var total-co2-saved uint u0)
(define-data-var total-cost-savings uint u0)
(define-data-var total-waste-diverted uint u0)

;; Data Maps
(define-map resource-flows
  { flow-id: uint }
  {
    source-company: principal,
    destination-company: principal,
    material-type: (string-ascii 100),
    quantity: uint,
    flow-efficiency: uint,
    transport-distance: uint,
    carbon-footprint: uint,
    cost-savings: uint,
    flow-date: uint,
    optimization-status: (string-ascii 30)
  }
)

(define-map environmental-impact-records
  { impact-id: uint }
  {
    company: principal,
    period: uint,
    waste-diverted: uint,
    co2-emissions-saved: uint,
    energy-saved: uint,
    water-saved: uint,
    raw-materials-saved: uint,
    economic-value-created: uint,
    measurement-date: uint,
    verified: bool,
    verifier: principal
  }
)

(define-map optimization-algorithms
  { optimization-id: uint }
  {
    algorithm-name: (string-ascii 100),
    version: (string-ascii 20),
    parameters: (string-ascii 500),
    efficiency-target: uint,
    cost-reduction-target: uint,
    environmental-impact-target: uint,
    created-date: uint,
    active: bool,
    performance-score: uint
  }
)

(define-map sustainability-metrics
  { company: principal, period: uint }
  {
    waste-generation-rate: uint,
    recycling-rate: uint,
    reuse-rate: uint,
    energy-efficiency: uint,
    carbon-intensity: uint,
    circular-material-use-rate: uint,
    resource-productivity: uint,
    sustainability-score: uint,
    improvement-recommendations: (string-ascii 400)
  }
)

(define-map cost-benefit-analysis
  { company: principal, analysis-period: uint }
  {
    investment-costs: uint,
    operational-savings: uint,
    disposal-cost-reduction: uint,
    revenue-from-waste: uint,
    environmental-cost-avoidance: uint,
    total-benefits: uint,
    roi-percentage: uint,
    payback-period-months: uint,
    net-present-value: uint
  }
)

(define-map waste-reduction-strategies
  { company: principal, strategy-id: uint }
  {
    strategy-name: (string-ascii 100),
    description: (string-ascii 400),
    implementation-cost: uint,
    expected-waste-reduction: uint,
    expected-cost-savings: uint,
    timeline-months: uint,
    priority-level: (string-ascii 20),
    status: (string-ascii 30),
    implementation-date: uint
  }
)

(define-map circular-economy-indicators
  { indicator-id: uint }
  {
    indicator-name: (string-ascii 100),
    measurement-unit: (string-ascii 30),
    baseline-value: uint,
    current-value: uint,
    target-value: uint,
    improvement-percentage: uint,
    measurement-frequency: (string-ascii 20),
    last-updated: uint,
    trend: (string-ascii 20)
  }
)

;; Private Functions

;; Authorization checks
(define-private (is-contract-admin (user principal))
  (is-eq user (var-get contract-admin))
)

;; Optimization calculations
(define-private (calculate-flow-efficiency (distance uint) (quantity uint) (transport-method (string-ascii 50)))
  (let (
    (base-efficiency u100)
    (distance-penalty (if (> distance u100) (/ distance u10) u0))
    (quantity-bonus (if (> quantity u1000) u10 u0))
  )
    (if (> base-efficiency distance-penalty)
      (+ (- base-efficiency distance-penalty) quantity-bonus)
      u1
    )
  )
)

(define-private (calculate-carbon-footprint (distance uint) (quantity uint) (material-type (string-ascii 100)))
  ;; Simplified calculation - in production would use complex emission factors
  (let (
    (emission-factor u2) ;; kg CO2 per km per ton
    (material-factor (if (is-eq material-type "metals") u150 u100)) ;; percentage
  )
    (/ (* (* distance quantity emission-factor) material-factor) u100)
  )
)

(define-private (calculate-cost-savings (quantity uint) (disposal-cost-per-unit uint) (transport-cost uint))
  (let (
    (disposal-savings (* quantity disposal-cost-per-unit))
    (net-savings (if (> disposal-savings transport-cost) 
                    (- disposal-savings transport-cost)
                    u0))
  )
    net-savings
  )
)

(define-private (calculate-sustainability-score 
  (waste-gen uint) (recycling uint) (reuse uint) (energy-eff uint) (carbon-int uint)
)
  (let (
    (waste-score (if (> waste-gen u0) (/ u10000 waste-gen) u100))
    (recycling-score recycling)
    (reuse-score reuse)
    (energy-score energy-eff)
    (carbon-score (if (> carbon-int u0) (/ u10000 carbon-int) u100))
    (total-score (/ (+ waste-score recycling-score reuse-score energy-score carbon-score) u5))
  )
    (if (> total-score u100) u100 total-score)
  )
)

;; Public Functions

;; Record resource flow
(define-public (record-resource-flow
  (source-company principal)
  (destination-company principal)
  (material-type (string-ascii 100))
  (quantity uint)
  (transport-distance uint)
  (disposal-cost-per-unit uint)
  (transport-cost uint)
)
  (let (
    (flow-id (var-get next-flow-id))
    (flow-efficiency (calculate-flow-efficiency transport-distance quantity "truck"))
    (carbon-footprint (calculate-carbon-footprint transport-distance quantity material-type))
    (cost-savings (calculate-cost-savings quantity disposal-cost-per-unit transport-cost))
  )
    (asserts! (> quantity u0) err-invalid-input)
    (asserts! (> (len material-type) u0) err-invalid-input)
    (asserts! (not (is-eq source-company destination-company)) err-invalid-input)
    
    (map-set resource-flows
      { flow-id: flow-id }
      {
        source-company: source-company,
        destination-company: destination-company,
        material-type: material-type,
        quantity: quantity,
        flow-efficiency: flow-efficiency,
        transport-distance: transport-distance,
        carbon-footprint: carbon-footprint,
        cost-savings: cost-savings,
        flow-date: stacks-block-height,
        optimization-status: "recorded"
      }
    )
    
    ;; Update global metrics
    (var-set total-co2-saved (+ (var-get total-co2-saved) carbon-footprint))
    (var-set total-cost-savings (+ (var-get total-cost-savings) cost-savings))
    (var-set total-waste-diverted (+ (var-get total-waste-diverted) quantity))
    
    (var-set next-flow-id (+ flow-id u1))
    (ok flow-id)
  )
)

;; Record environmental impact
(define-public (record-environmental-impact
  (company principal)
  (period uint)
  (waste-diverted uint)
  (co2-emissions-saved uint)
  (energy-saved uint)
  (water-saved uint)
  (raw-materials-saved uint)
  (economic-value-created uint)
)
  (let (
    (impact-id (var-get next-impact-record-id))
  )
    (asserts! (> period u0) err-invalid-period)
    (asserts! (or (is-contract-admin tx-sender) (is-eq tx-sender company)) err-insufficient-permissions)
    
    (map-set environmental-impact-records
      { impact-id: impact-id }
      {
        company: company,
        period: period,
        waste-diverted: waste-diverted,
        co2-emissions-saved: co2-emissions-saved,
        energy-saved: energy-saved,
        water-saved: water-saved,
        raw-materials-saved: raw-materials-saved,
        economic-value-created: economic-value-created,
        measurement-date: stacks-block-height,
        verified: false,
        verifier: contract-owner
      }
    )
    
    (var-set next-impact-record-id (+ impact-id u1))
    (ok impact-id)
  )
)

;; Create optimization algorithm
(define-public (create-optimization-algorithm
  (algorithm-name (string-ascii 100))
  (version (string-ascii 20))
  (parameters (string-ascii 500))
  (efficiency-target uint)
  (cost-reduction-target uint)
  (environmental-impact-target uint)
)
  (let (
    (optimization-id (var-get next-optimization-id))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (asserts! (> (len algorithm-name) u0) err-invalid-input)
    (asserts! (<= efficiency-target u100) err-invalid-input)
    
    (map-set optimization-algorithms
      { optimization-id: optimization-id }
      {
        algorithm-name: algorithm-name,
        version: version,
        parameters: parameters,
        efficiency-target: efficiency-target,
        cost-reduction-target: cost-reduction-target,
        environmental-impact-target: environmental-impact-target,
        created-date: stacks-block-height,
        active: true,
        performance-score: u0
      }
    )
    
    (var-set next-optimization-id (+ optimization-id u1))
    (ok optimization-id)
  )
)

;; Calculate sustainability metrics
(define-public (calculate-sustainability-metrics
  (company principal)
  (period uint)
  (waste-generation-rate uint)
  (recycling-rate uint)
  (reuse-rate uint)
  (energy-efficiency uint)
  (carbon-intensity uint)
  (circular-material-use-rate uint)
  (resource-productivity uint)
)
  (let (
    (sustainability-score (calculate-sustainability-score 
      waste-generation-rate recycling-rate reuse-rate energy-efficiency carbon-intensity))
    (recommendations "Increase recycling and reduce waste generation")
  )
    (asserts! (or (is-contract-admin tx-sender) (is-eq tx-sender company)) err-insufficient-permissions)
    (asserts! (<= recycling-rate u100) err-invalid-input)
    (asserts! (<= reuse-rate u100) err-invalid-input)
    
    (map-set sustainability-metrics
      { company: company, period: period }
      {
        waste-generation-rate: waste-generation-rate,
        recycling-rate: recycling-rate,
        reuse-rate: reuse-rate,
        energy-efficiency: energy-efficiency,
        carbon-intensity: carbon-intensity,
        circular-material-use-rate: circular-material-use-rate,
        resource-productivity: resource-productivity,
        sustainability-score: sustainability-score,
        improvement-recommendations: recommendations
      }
    )
    
    (ok sustainability-score)
  )
)

;; Perform cost-benefit analysis
(define-public (perform-cost-benefit-analysis
  (company principal)
  (analysis-period uint)
  (investment-costs uint)
  (operational-savings uint)
  (disposal-cost-reduction uint)
  (revenue-from-waste uint)
  (environmental-cost-avoidance uint)
)
  (let (
    (total-benefits (+ operational-savings disposal-cost-reduction revenue-from-waste environmental-cost-avoidance))
    (roi-percentage (if (> investment-costs u0) 
                      (/ (* (- total-benefits investment-costs) u100) investment-costs)
                      u0))
    (payback-months (if (> operational-savings u0)
                      (/ (* investment-costs u12) operational-savings)
                      u999))
    (npv (if (> total-benefits investment-costs) (- total-benefits investment-costs) u0))
  )
    (asserts! (or (is-contract-admin tx-sender) (is-eq tx-sender company)) err-insufficient-permissions)
    (asserts! (> analysis-period u0) err-invalid-period)
    
    (map-set cost-benefit-analysis
      { company: company, analysis-period: analysis-period }
      {
        investment-costs: investment-costs,
        operational-savings: operational-savings,
        disposal-cost-reduction: disposal-cost-reduction,
        revenue-from-waste: revenue-from-waste,
        environmental-cost-avoidance: environmental-cost-avoidance,
        total-benefits: total-benefits,
        roi-percentage: roi-percentage,
        payback-period-months: payback-months,
        net-present-value: npv
      }
    )
    
    (ok { roi: roi-percentage, payback: payback-months, npv: npv })
  )
)

;; Create waste reduction strategy
(define-public (create-waste-reduction-strategy
  (company principal)
  (strategy-id uint)
  (strategy-name (string-ascii 100))
  (description (string-ascii 400))
  (implementation-cost uint)
  (expected-waste-reduction uint)
  (expected-cost-savings uint)
  (timeline-months uint)
  (priority-level (string-ascii 20))
)
  (begin
    (asserts! (or (is-contract-admin tx-sender) (is-eq tx-sender company)) err-insufficient-permissions)
    (asserts! (> (len strategy-name) u0) err-invalid-input)
    (asserts! (> expected-waste-reduction u0) err-invalid-input)
    
    (map-set waste-reduction-strategies
      { company: company, strategy-id: strategy-id }
      {
        strategy-name: strategy-name,
        description: description,
        implementation-cost: implementation-cost,
        expected-waste-reduction: expected-waste-reduction,
        expected-cost-savings: expected-cost-savings,
        timeline-months: timeline-months,
        priority-level: priority-level,
        status: "planned",
        implementation-date: u0
      }
    )
    
    (ok true)
  )
)

;; Verify environmental impact
(define-public (verify-environmental-impact
  (impact-id uint)
  (approved bool)
)
  (let (
    (impact (unwrap! (map-get? environmental-impact-records { impact-id: impact-id }) err-not-found))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    
    (map-set environmental-impact-records
      { impact-id: impact-id }
      (merge impact {
        verified: approved,
        verifier: tx-sender
      })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-resource-flow (flow-id uint))
  (map-get? resource-flows { flow-id: flow-id })
)

(define-read-only (get-environmental-impact (impact-id uint))
  (map-get? environmental-impact-records { impact-id: impact-id })
)

(define-read-only (get-optimization-algorithm (optimization-id uint))
  (map-get? optimization-algorithms { optimization-id: optimization-id })
)

(define-read-only (get-sustainability-metrics (company principal) (period uint))
  (map-get? sustainability-metrics { company: company, period: period })
)

(define-read-only (get-cost-benefit-analysis (company principal) (analysis-period uint))
  (map-get? cost-benefit-analysis { company: company, analysis-period: analysis-period })
)

(define-read-only (get-waste-reduction-strategy (company principal) (strategy-id uint))
  (map-get? waste-reduction-strategies { company: company, strategy-id: strategy-id })
)

(define-read-only (get-global-impact-stats)
  {
    admin: (var-get contract-admin),
    total-flows: (- (var-get next-flow-id) u1),
    total-impact-records: (- (var-get next-impact-record-id) u1),
    total-optimizations: (- (var-get next-optimization-id) u1),
    co2-saved: (var-get total-co2-saved),
    cost-savings: (var-get total-cost-savings),
    waste-diverted: (var-get total-waste-diverted)
  }
)

