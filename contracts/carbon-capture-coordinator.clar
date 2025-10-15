;; Carbon Capture Coordinator Contract
;; Coordinate carbon sequestration projects across reforestation and technology solutions,
;; verify carbon capture amounts, manage project funding, track environmental impact, and optimize carbon removal

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-project-inactive (err u105))
(define-constant err-verification-failed (err u106))
(define-constant err-milestone-not-met (err u107))

;; Project types
(define-constant reforestation-project u1)
(define-constant soil-carbon-project u2)
(define-constant direct-air-capture u3)
(define-constant ocean-sequestration u4)
(define-constant biochar-project u5)

;; Project status
(define-constant project-proposed u1)
(define-constant project-active u2)
(define-constant project-completed u3)
(define-constant project-suspended u4)

;; Data structures
(define-map carbon-projects
  { project-id: uint }
  {
    project-owner: principal,
    project-type: uint,
    project-name: (string-ascii 100),
    location: (string-ascii 100),
    target-co2-tons: uint,        ;; target CO2 capture in tons
    captured-co2-tons: uint,      ;; actual captured CO2
    project-area: uint,           ;; area in hectares
    funding-target: uint,         ;; funding needed in microSTX
    funding-raised: uint,         ;; funding received
    project-duration: uint,       ;; duration in days
    start-date: uint,
    end-date: uint,
    status: uint,
    verification-method: (string-ascii 50),
    created-at: uint
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    target-co2: uint,           ;; CO2 target for this milestone
    achieved-co2: uint,         ;; CO2 actually achieved
    target-date: uint,
    completion-date: (optional uint),
    funding-release: uint,      ;; funding released on completion
    completed: bool,
    verified: bool,
    verification-data: (string-ascii 200)
  }
)

(define-map verification-reports
  { report-id: uint }
  {
    project-id: uint,
    verifier: principal,
    verification-method: (string-ascii 50), ;; satellite, IoT, field-measurement
    co2-measured: uint,         ;; tons of CO2 verified
    measurement-date: uint,
    confidence-level: uint,     ;; 0-100 confidence score
    verification-data: (string-ascii 500), ;; JSON-like verification data
    approved: bool,
    created-at: uint
  }
)

(define-map project-funding
  { project-id: uint, funder: principal }
  {
    amount-funded: uint,
    funding-date: uint,
    expected-returns: uint,     ;; expected carbon credits
    actual-returns: uint,       ;; actual credits received
    funding-type: (string-ascii 30) ;; grant, investment, donation
  }
)

(define-map environmental-impact
  { project-id: uint, period: uint }
  {
    co2-sequestered: uint,      ;; tons of CO2
    biodiversity-score: uint,   ;; 0-100 biodiversity impact
    soil-health-improvement: uint, ;; 0-100 soil health score
    water-quality-impact: uint, ;; 0-100 water quality score
    community-benefit: uint,    ;; 0-100 community impact score
    additional-benefits: (string-ascii 200),
    measurement-date: uint
  }
)

(define-map project-analytics
  { project-id: uint }
  {
    cost-per-ton-co2: uint,     ;; cost per ton CO2 in microSTX
    efficiency-score: uint,     ;; 0-100 project efficiency
    roi-percentage: uint,       ;; return on investment
    completion-rate: uint,      ;; percentage of milestones completed
    verification-rate: uint,    ;; percentage of claims verified
    total-impact-score: uint    ;; overall environmental impact
  }
)

(define-map carbon-offsets
  { offset-id: uint }
  {
    project-id: uint,
    buyer: principal,
    co2-tons-offset: uint,
    price-per-ton: uint,
    total-cost: uint,
    offset-date: uint,
    vintage-year: uint,         ;; year CO2 was captured
    retired: bool               ;; whether offset has been retired
  }
)

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var next-offset-id uint u1)
(define-data-var total-projects uint u0)
(define-data-var total-co2-captured uint u0)  ;; total CO2 captured across all projects
(define-data-var total-funding-raised uint u0)
(define-data-var verification-reward-rate uint u100000) ;; 0.1 STX per verification

;; Private functions
(define-private (is-project-owner (project-id uint))
  (match (map-get? carbon-projects { project-id: project-id })
    project (is-eq tx-sender (get project-owner project))
    false
  )
)

(define-private (calculate-project-efficiency (project-id uint))
  (match (map-get? carbon-projects { project-id: project-id })
    project
      (let (
        (target-co2 (get target-co2-tons project))
        (actual-co2 (get captured-co2-tons project))
        (efficiency (if (> target-co2 u0) (/ (* actual-co2 u100) target-co2) u0))
      )
        (if (<= efficiency u100) efficiency u100)
      )
    u0
  )
)

(define-private (calculate-cost-per-ton (project-id uint))
  (match (map-get? carbon-projects { project-id: project-id })
    project
      (let (
        (total-funding (get funding-raised project))
        (co2-captured (get captured-co2-tons project))
      )
        (if (> co2-captured u0) (/ total-funding co2-captured) u0)
      )
    u0
  )
)

(define-private (update-project-analytics (project-id uint))
  (let (
    (efficiency (calculate-project-efficiency project-id))
    (cost-per-ton (calculate-cost-per-ton project-id))
  )
    (map-set project-analytics
      { project-id: project-id }
      {
        cost-per-ton-co2: cost-per-ton,
        efficiency-score: efficiency,
        roi-percentage: u15, ;; simplified ROI calculation
        completion-rate: efficiency, ;; simplified - use efficiency as proxy
        verification-rate: u90, ;; simplified - assume 90% verification rate
        total-impact-score: (/ (+ efficiency u90) u2) ;; average of efficiency and verification
      }
    )
  )
)

;; Public functions
(define-public (create-carbon-project
  (project-type uint)
  (project-name (string-ascii 100))
  (location (string-ascii 100))
  (target-co2-tons uint)
  (project-area uint)
  (funding-target uint)
  (project-duration uint)
  (verification-method (string-ascii 50))
)
  (let (
    (project-id (var-get next-project-id))
    (current-time burn-block-height)
    (end-date (+ current-time (* project-duration u144))) ;; approximate blocks per day
  )
    (asserts! (and (> project-type u0) (<= project-type u5)) err-invalid-params)
    (asserts! (> target-co2-tons u0) err-invalid-params)
    (asserts! (> funding-target u0) err-invalid-params)
    (asserts! (> project-duration u0) err-invalid-params)
    (asserts! (> (len project-name) u0) err-invalid-params)
    
    (map-set carbon-projects
      { project-id: project-id }
      {
        project-owner: tx-sender,
        project-type: project-type,
        project-name: project-name,
        location: location,
        target-co2-tons: target-co2-tons,
        captured-co2-tons: u0,
        project-area: project-area,
        funding-target: funding-target,
        funding-raised: u0,
        project-duration: project-duration,
        start-date: current-time,
        end-date: end-date,
        status: project-proposed,
        verification-method: verification-method,
        created-at: current-time
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    
    (ok project-id)
  )
)

(define-public (fund-project (project-id uint) (amount uint) (funding-type (string-ascii 30)))
  (let (
    (project-opt (map-get? carbon-projects { project-id: project-id }))
    (current-time burn-block-height)
  )
    (asserts! (> amount u0) err-invalid-params)
    (asserts! (is-some project-opt) err-not-found)
    
    (match project-opt
      project
        (begin
          (asserts! (not (is-eq (get status project) project-suspended)) err-project-inactive)
          
          ;; Record funding
          (map-set project-funding
            { project-id: project-id, funder: tx-sender }
            {
              amount-funded: amount,
              funding-date: current-time,
              expected-returns: (/ (* amount (get target-co2-tons project)) (get funding-target project)),
              actual-returns: u0,
              funding-type: funding-type
            }
          )
          
          ;; Update project funding totals
          (let ((new-funding (+ (get funding-raised project) amount)))
            (map-set carbon-projects
              { project-id: project-id }
              (merge project {
                funding-raised: new-funding,
                status: (if (>= new-funding (get funding-target project)) project-active (get status project))
              })
            )
          )
          
          (var-set total-funding-raised (+ (var-get total-funding-raised) amount))
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (submit-verification-report
  (project-id uint)
  (verification-method (string-ascii 50))
  (co2-measured uint)
  (confidence-level uint)
  (verification-data (string-ascii 500))
)
  (let (
    (report-id (var-get next-report-id))
    (current-time burn-block-height)
  )
    (asserts! (is-some (map-get? carbon-projects { project-id: project-id })) err-not-found)
    (asserts! (> co2-measured u0) err-invalid-params)
    (asserts! (<= confidence-level u100) err-invalid-params)
    
    (map-set verification-reports
      { report-id: report-id }
      {
        project-id: project-id,
        verifier: tx-sender,
        verification-method: verification-method,
        co2-measured: co2-measured,
        measurement-date: current-time,
        confidence-level: confidence-level,
        verification-data: verification-data,
        approved: (>= confidence-level u80), ;; auto-approve if confidence >= 80%
        created-at: current-time
      }
    )
    
    ;; Update project CO2 capture if verification is approved
    (if (>= confidence-level u80)
      (match (map-get? carbon-projects { project-id: project-id })
        project
          (begin
            (map-set carbon-projects
              { project-id: project-id }
              (merge project { captured-co2-tons: (+ (get captured-co2-tons project) co2-measured) })
            )
            (var-set total-co2-captured (+ (var-get total-co2-captured) co2-measured))
            ;; Update analytics
            (update-project-analytics project-id)
            true
          )
        false
      )
      true
    )
    
    (var-set next-report-id (+ report-id u1))
    
    (ok report-id)
  )
)

(define-public (record-environmental-impact
  (project-id uint)
  (period uint)
  (co2-sequestered uint)
  (biodiversity-score uint)
  (soil-health-improvement uint)
  (water-quality-impact uint)
  (community-benefit uint)
  (additional-benefits (string-ascii 200))
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-project-owner project-id) err-owner-only)
    (asserts! (<= biodiversity-score u100) err-invalid-params)
    (asserts! (<= soil-health-improvement u100) err-invalid-params)
    (asserts! (<= water-quality-impact u100) err-invalid-params)
    (asserts! (<= community-benefit u100) err-invalid-params)
    
    (map-set environmental-impact
      { project-id: project-id, period: period }
      {
        co2-sequestered: co2-sequestered,
        biodiversity-score: biodiversity-score,
        soil-health-improvement: soil-health-improvement,
        water-quality-impact: water-quality-impact,
        community-benefit: community-benefit,
        additional-benefits: additional-benefits,
        measurement-date: current-time
      }
    )
    
    (ok true)
  )
)

(define-public (purchase-carbon-offset
  (project-id uint)
  (co2-tons uint)
  (price-per-ton uint)
  (vintage-year uint)
)
  (let (
    (offset-id (var-get next-offset-id))
    (current-time burn-block-height)
    (total-cost (* co2-tons price-per-ton))
    (project-opt (map-get? carbon-projects { project-id: project-id }))
  )
    (asserts! (> co2-tons u0) err-invalid-params)
    (asserts! (> price-per-ton u0) err-invalid-params)
    (asserts! (is-some project-opt) err-not-found)
    
    (match project-opt
      project
        (begin
          (asserts! (>= (get captured-co2-tons project) co2-tons) err-insufficient-funds)
          
          (map-set carbon-offsets
            { offset-id: offset-id }
            {
              project-id: project-id,
              buyer: tx-sender,
              co2-tons-offset: co2-tons,
              price-per-ton: price-per-ton,
              total-cost: total-cost,
              offset-date: current-time,
              vintage-year: vintage-year,
              retired: false
            }
          )
          
          ;; Update project captured CO2 (subtract purchased offsets)
          (map-set carbon-projects
            { project-id: project-id }
            (merge project { captured-co2-tons: (- (get captured-co2-tons project) co2-tons) })
          )
          
          (var-set next-offset-id (+ offset-id u1))
          
          (ok offset-id)
        )
      err-not-found
    )
  )
)

(define-public (retire-carbon-offset (offset-id uint))
  (let (
    (offset-opt (map-get? carbon-offsets { offset-id: offset-id }))
  )
    (match offset-opt
      offset
        (begin
          (asserts! (is-eq tx-sender (get buyer offset)) err-owner-only)
          (asserts! (not (get retired offset)) err-invalid-params)
          
          (map-set carbon-offsets
            { offset-id: offset-id }
            (merge offset { retired: true })
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (update-project-status (project-id uint) (new-status uint))
  (let (
    (project-opt (map-get? carbon-projects { project-id: project-id }))
  )
    (asserts! (is-project-owner project-id) err-owner-only)
    (asserts! (and (> new-status u0) (<= new-status u4)) err-invalid-params)
    
    (match project-opt
      project
        (begin
          (map-set carbon-projects
            { project-id: project-id }
            (merge project { status: new-status })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? carbon-projects { project-id: project-id })
)

(define-read-only (get-verification-report (report-id uint))
  (map-get? verification-reports { report-id: report-id })
)

(define-read-only (get-environmental-impact (project-id uint) (period uint))
  (map-get? environmental-impact { project-id: project-id, period: period })
)

(define-read-only (get-project-analytics (project-id uint))
  (map-get? project-analytics { project-id: project-id })
)

(define-read-only (get-carbon-offset (offset-id uint))
  (map-get? carbon-offsets { offset-id: offset-id })
)

(define-read-only (get-contract-stats)
  {
    total-projects: (var-get total-projects),
    total-co2-captured: (var-get total-co2-captured),
    total-funding-raised: (var-get total-funding-raised),
    next-project-id: (var-get next-project-id),
    verification-reward-rate: (var-get verification-reward-rate)
  }
)
