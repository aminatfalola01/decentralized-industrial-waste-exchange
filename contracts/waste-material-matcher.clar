;; Waste Material Matcher Contract
;; Match industrial waste materials with potential users, verify material quality, coordinate transportation,
;; ensure safety standards, and facilitate waste-to-resource transactions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-insufficient-permissions (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-quality-failed (err u106))
(define-constant err-safety-failed (err u107))
(define-constant err-insufficient-quantity (err u108))

;; Data Variables
(define-data-var next-material-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var next-transaction-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var total-materials-matched uint u0)
(define-data-var total-transactions-completed uint u0)

;; Data Maps
(define-map material-specifications
  { material-id: uint }
  {
    name: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 500),
    chemical-composition: (string-ascii 300),
    physical-properties: (string-ascii 300),
    safety-classification: (string-ascii 50),
    environmental-impact: (string-ascii 200),
    created-by: principal,
    created-date: uint,
    verified: bool
  }
)

(define-map waste-listings
  { listing-id: uint }
  {
    material-id: uint,
    supplier: principal,
    quantity-available: uint,
    unit-of-measure: (string-ascii 20),
    location: (string-ascii 200),
    price-per-unit: uint,
    quality-grade: (string-ascii 20),
    availability-date: uint,
    expiration-date: uint,
    status: (string-ascii 20),
    quality-verified: bool,
    safety-certified: bool
  }
)

(define-map demand-requests
  { request-id: uint }
  {
    material-id: uint,
    requester: principal,
    quantity-needed: uint,
    max-price-per-unit: uint,
    delivery-location: (string-ascii 200),
    required-quality-grade: (string-ascii 20),
    deadline: uint,
    status: (string-ascii 20),
    special-requirements: (string-ascii 300)
  }
)

(define-map material-matches
  { match-id: uint }
  {
    listing-id: uint,
    request-id: uint,
    match-score: uint,
    matched-quantity: uint,
    agreed-price: uint,
    transportation-cost: uint,
    match-date: uint,
    status: (string-ascii 20),
    match-algorithm-version: (string-ascii 20)
  }
)

(define-map quality-verifications
  { material-id: uint, verification-id: uint }
  {
    verifier: principal,
    verification-date: uint,
    test-results: (string-ascii 500),
    grade-assigned: (string-ascii 20),
    compliance-status: bool,
    certification-body: (string-ascii 100),
    certificate-number: (string-ascii 50),
    expiration-date: uint
  }
)

(define-map transportation-coordination
  { match-id: uint }
  {
    transport-provider: principal,
    pickup-location: (string-ascii 200),
    delivery-location: (string-ascii 200),
    transport-method: (string-ascii 50),
    estimated-cost: uint,
    pickup-date: uint,
    delivery-date: uint,
    safety-requirements: (string-ascii 300),
    status: (string-ascii 20)
  }
)

(define-map transaction-records
  { transaction-id: uint }
  {
    match-id: uint,
    buyer: principal,
    seller: principal,
    material-id: uint,
    quantity: uint,
    total-amount: uint,
    transaction-date: uint,
    payment-status: (string-ascii 20),
    delivery-status: (string-ascii 20),
    completion-date: uint,
    environmental-impact-saved: uint
  }
)

(define-map safety-standards
  { material-id: uint }
  {
    hazard-classification: (string-ascii 50),
    handling-requirements: (string-ascii 400),
    storage-requirements: (string-ascii 300),
    transport-regulations: (string-ascii 300),
    safety-equipment-needed: (string-ascii 200),
    emergency-procedures: (string-ascii 400),
    regulatory-compliance: (string-ascii 200)
  }
)

;; Private Functions

;; Authorization checks
(define-private (is-contract-admin (user principal))
  (is-eq user (var-get contract-admin))
)

(define-private (is-listing-owner (listing-id uint) (user principal))
  (match (map-get? waste-listings { listing-id: listing-id })
    listing (is-eq (get supplier listing) user)
    false
  )
)

(define-private (is-request-owner (request-id uint) (user principal))
  (match (map-get? demand-requests { request-id: request-id })
    request (is-eq (get requester request) user)
    false
  )
)

;; Matching algorithm
(define-private (calculate-match-score (listing-id uint) (request-id uint))
  (let (
    (listing (unwrap! (map-get? waste-listings { listing-id: listing-id }) u0))
    (request (unwrap! (map-get? demand-requests { request-id: request-id }) u0))
    (material-match (if (is-eq (get material-id listing) (get material-id request)) u30 u0))
    (quantity-match (if (>= (get quantity-available listing) (get quantity-needed request)) u25 u0))
    (price-match (if (<= (get price-per-unit listing) (get max-price-per-unit request)) u20 u0))
    (quality-match (if (>= (len (get quality-grade listing)) (len (get required-quality-grade request))) u15 u0))
    (timing-match (if (>= (get availability-date listing) (get deadline request)) u0 u10))
  )
    (+ material-match quantity-match price-match quality-match timing-match)
  )
)

;; Quality verification helper
(define-private (verify-material-quality (material-id uint) (test-results (string-ascii 500)))
  (let (
    (material (unwrap! (map-get? material-specifications { material-id: material-id }) false))
    (safety-std (map-get? safety-standards { material-id: material-id }))
  )
    ;; Simplified verification - in production would involve complex testing protocols
    (and 
      (> (len test-results) u10)
      (get verified material)
      (is-some safety-std)
    )
  )
)

;; Public Functions

;; Register new material specification
(define-public (register-material-specification
  (name (string-ascii 100))
  (category (string-ascii 50))
  (description (string-ascii 500))
  (chemical-composition (string-ascii 300))
  (physical-properties (string-ascii 300))
  (safety-classification (string-ascii 50))
  (environmental-impact (string-ascii 200))
)
  (let (
    (material-id (var-get next-material-id))
  )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len category) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    
    (map-set material-specifications
      { material-id: material-id }
      {
        name: name,
        category: category,
        description: description,
        chemical-composition: chemical-composition,
        physical-properties: physical-properties,
        safety-classification: safety-classification,
        environmental-impact: environmental-impact,
        created-by: tx-sender,
        created-date: stacks-block-height,
        verified: false
      }
    )
    
    (var-set next-material-id (+ material-id u1))
    (ok material-id)
  )
)

;; Create waste listing
(define-public (create-waste-listing
  (material-id uint)
  (quantity-available uint)
  (unit-of-measure (string-ascii 20))
  (location (string-ascii 200))
  (price-per-unit uint)
  (quality-grade (string-ascii 20))
  (availability-date uint)
  (expiration-date uint)
)
  (let (
    (listing-id (var-get next-listing-id))
    (material (unwrap! (map-get? material-specifications { material-id: material-id }) err-not-found))
  )
    (asserts! (> quantity-available u0) err-invalid-input)
    (asserts! (> (len location) u0) err-invalid-input)
    (asserts! (> expiration-date availability-date) err-invalid-input)
    
    (map-set waste-listings
      { listing-id: listing-id }
      {
        material-id: material-id,
        supplier: tx-sender,
        quantity-available: quantity-available,
        unit-of-measure: unit-of-measure,
        location: location,
        price-per-unit: price-per-unit,
        quality-grade: quality-grade,
        availability-date: availability-date,
        expiration-date: expiration-date,
        status: "active",
        quality-verified: false,
        safety-certified: false
      }
    )
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Create demand request
(define-public (create-demand-request
  (material-id uint)
  (quantity-needed uint)
  (max-price-per-unit uint)
  (delivery-location (string-ascii 200))
  (required-quality-grade (string-ascii 20))
  (deadline uint)
  (special-requirements (string-ascii 300))
)
  (let (
    (request-id (var-get next-listing-id)) ;; Reusing counter for simplicity
    (material (unwrap! (map-get? material-specifications { material-id: material-id }) err-not-found))
  )
    (asserts! (> quantity-needed u0) err-invalid-input)
    (asserts! (> (len delivery-location) u0) err-invalid-input)
    (asserts! (> deadline stacks-block-height) err-invalid-input)
    
    (map-set demand-requests
      { request-id: request-id }
      {
        material-id: material-id,
        requester: tx-sender,
        quantity-needed: quantity-needed,
        max-price-per-unit: max-price-per-unit,
        delivery-location: delivery-location,
        required-quality-grade: required-quality-grade,
        deadline: deadline,
        status: "active",
        special-requirements: special-requirements
      }
    )
    
    (var-set next-listing-id (+ request-id u1))
    (ok request-id)
  )
)

;; Verify material quality
(define-public (verify-material-quality-external
  (material-id uint)
  (verification-id uint)
  (test-results (string-ascii 500))
  (grade-assigned (string-ascii 20))
  (certification-body (string-ascii 100))
  (certificate-number (string-ascii 50))
  (expiration-date uint)
)
  (let (
    (material (unwrap! (map-get? material-specifications { material-id: material-id }) err-not-found))
    (quality-check (verify-material-quality material-id test-results))
  )
    (asserts! (or (is-contract-admin tx-sender) (is-eq tx-sender (get created-by material))) err-insufficient-permissions)
    (asserts! quality-check err-quality-failed)
    (asserts! (> (len test-results) u10) err-invalid-input)
    
    (map-set quality-verifications
      { material-id: material-id, verification-id: verification-id }
      {
        verifier: tx-sender,
        verification-date: stacks-block-height,
        test-results: test-results,
        grade-assigned: grade-assigned,
        compliance-status: true,
        certification-body: certification-body,
        certificate-number: certificate-number,
        expiration-date: expiration-date
      }
    )
    
    ;; Update material verification status
    (map-set material-specifications
      { material-id: material-id }
      (merge material { verified: true })
    )
    
    (ok true)
  )
)

;; Create material match
(define-public (create-match
  (listing-id uint)
  (request-id uint)
  (matched-quantity uint)
  (agreed-price uint)
  (transportation-cost uint)
)
  (let (
    (match-id (var-get next-match-id))
    (listing (unwrap! (map-get? waste-listings { listing-id: listing-id }) err-not-found))
    (request (unwrap! (map-get? demand-requests { request-id: request-id }) err-not-found))
    (match-score (calculate-match-score listing-id request-id))
  )
    (asserts! (or (is-listing-owner listing-id tx-sender) (is-request-owner request-id tx-sender)) err-insufficient-permissions)
    (asserts! (<= matched-quantity (get quantity-available listing)) err-insufficient-quantity)
    (asserts! (<= matched-quantity (get quantity-needed request)) err-insufficient-quantity)
    (asserts! (> match-score u50) err-invalid-input) ;; Minimum match score threshold
    
    (map-set material-matches
      { match-id: match-id }
      {
        listing-id: listing-id,
        request-id: request-id,
        match-score: match-score,
        matched-quantity: matched-quantity,
        agreed-price: agreed-price,
        transportation-cost: transportation-cost,
        match-date: stacks-block-height,
        status: "pending",
        match-algorithm-version: "v1.0"
      }
    )
    
    (var-set next-match-id (+ match-id u1))
    (var-set total-materials-matched (+ (var-get total-materials-matched) matched-quantity))
    (ok match-id)
  )
)

;; Complete transaction
(define-public (complete-transaction
  (match-id uint)
  (environmental-impact-saved uint)
)
  (let (
    (transaction-id (var-get next-transaction-id))
    (match (unwrap! (map-get? material-matches { match-id: match-id }) err-not-found))
    (listing (unwrap! (map-get? waste-listings { listing-id: (get listing-id match) }) err-not-found))
    (request (unwrap! (map-get? demand-requests { request-id: (get request-id match) }) err-not-found))
    (total-amount (+ (get agreed-price match) (get transportation-cost match)))
  )
    (asserts! (or (is-eq tx-sender (get supplier listing)) (is-eq tx-sender (get requester request))) err-insufficient-permissions)
    (asserts! (is-eq (get status match) "pending") err-invalid-status)
    
    (map-set transaction-records
      { transaction-id: transaction-id }
      {
        match-id: match-id,
        buyer: (get requester request),
        seller: (get supplier listing),
        material-id: (get material-id listing),
        quantity: (get matched-quantity match),
        total-amount: total-amount,
        transaction-date: stacks-block-height,
        payment-status: "completed",
        delivery-status: "pending",
        completion-date: u0,
        environmental-impact-saved: environmental-impact-saved
      }
    )
    
    ;; Update match status
    (map-set material-matches
      { match-id: match-id }
      (merge match { status: "completed" })
    )
    
    (var-set next-transaction-id (+ transaction-id u1))
    (var-set total-transactions-completed (+ (var-get total-transactions-completed) u1))
    (ok transaction-id)
  )
)

;; Read-only Functions
(define-read-only (get-material-specification (material-id uint))
  (map-get? material-specifications { material-id: material-id })
)

(define-read-only (get-waste-listing (listing-id uint))
  (map-get? waste-listings { listing-id: listing-id })
)

(define-read-only (get-demand-request (request-id uint))
  (map-get? demand-requests { request-id: request-id })
)

(define-read-only (get-material-match (match-id uint))
  (map-get? material-matches { match-id: match-id })
)

(define-read-only (get-quality-verification (material-id uint) (verification-id uint))
  (map-get? quality-verifications { material-id: material-id, verification-id: verification-id })
)

(define-read-only (get-transaction-record (transaction-id uint))
  (map-get? transaction-records { transaction-id: transaction-id })
)

(define-read-only (get-platform-stats)
  {
    admin: (var-get contract-admin),
    total-materials: (- (var-get next-material-id) u1),
    total-listings: (- (var-get next-listing-id) u1),
    total-matches: (- (var-get next-match-id) u1),
    total-transactions: (- (var-get next-transaction-id) u1),
    materials-matched: (var-get total-materials-matched),
    transactions-completed: (var-get total-transactions-completed)
  }
)

