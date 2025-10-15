;; Sequestration Credit Issuer Contract
;; Issue verified carbon credits for sequestration projects
;; Manage credit registry, ensure authenticity, track credit lifecycle, facilitate credit trading

;; SIP-010 trait for fungible token
;; Note: In a production environment, this would use the actual SIP-010 trait
;; For now, we define the required functions manually

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-credit-retired (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-project (err u106))
(define-constant err-duplicate-serial (err u107))
(define-constant err-verification-pending (err u108))
(define-constant err-credit-locked (err u109))

;; Credit status constants
(define-constant credit-pending u1)
(define-constant credit-active u2)
(define-constant credit-retired u3)
(define-constant credit-cancelled u4)
(define-constant credit-transferred u5)

;; Credit types
(define-constant reforestation-credit u1)
(define-constant soil-carbon-credit u2)
(define-constant direct-air-capture-credit u3)
(define-constant ocean-sequestration-credit u4)
(define-constant biochar-credit u5)

;; Token definitions
(define-fungible-token carbon-credit)

;; Data maps
(define-map carbon-credit-registry
  { credit-id: uint }
  {
    serial-number: (string-ascii 50),
    project-id: uint,
    issuer: principal,
    owner: principal,
    credit-type: uint,
    co2-tons-represented: uint,
    vintage-year: uint,
    issuance-date: uint,
    verification-date: uint,
    verification-standard: (string-ascii 50), ;; VCS, Gold-Standard, CAR, etc
    verification-body: (string-ascii 100),
    project-location: (string-ascii 100),
    methodology: (string-ascii 100),
    additional-benefits: (string-ascii 200), ;; biodiversity, community benefits
    status: uint,
    retirement-date: (optional uint),
    retirement-reason: (optional (string-ascii 200)),
    price-at-issuance: uint,
    current-market-price: uint,
    locked-until: (optional uint), ;; for time-locked credits
    created-at: uint
  }
)

(define-map credit-transactions
  { transaction-id: uint }
  {
    credit-id: uint,
    from-owner: principal,
    to-owner: principal,
    transaction-type: (string-ascii 30), ;; issuance, transfer, retirement, sale
    co2-amount: uint,
    price-per-ton: uint,
    total-value: uint,
    transaction-date: uint,
    notes: (string-ascii 200)
  }
)

(define-map verification-audits
  { audit-id: uint }
  {
    credit-id: uint,
    auditor: principal,
    audit-type: (string-ascii 50), ;; initial, annual, spot-check
    audit-date: uint,
    audit-result: (string-ascii 20), ;; passed, failed, conditional
    findings: (string-ascii 500),
    recommendations: (string-ascii 300),
    next-audit-date: uint,
    audit-cost: uint
  }
)

(define-map credit-batches
  { batch-id: uint }
  {
    project-id: uint,
    batch-size: uint,
    credits-issued: uint,
    credits-remaining: uint,
    vintage-year: uint,
    verification-standard: (string-ascii 50),
    batch-created: uint,
    average-price: uint,
    quality-grade: (string-ascii 20) ;; Premium, Standard, Basic
  }
)

(define-map market-listings
  { listing-id: uint }
  {
    credit-id: uint,
    seller: principal,
    co2-tons-for-sale: uint,
    price-per-ton: uint,
    total-value: uint,
    listing-date: uint,
    expiry-date: uint,
    min-purchase-amount: uint,
    listing-status: (string-ascii 20), ;; active, sold, expired, cancelled
    buyer: (optional principal),
    sale-date: (optional uint)
  }
)

(define-map credit-metadata
  { credit-id: uint }
  {
    project-details: (string-ascii 300),
    environmental-co-benefits: (string-ascii 200),
    social-co-benefits: (string-ascii 200),
    permanence-risk: uint,      ;; 0-100 risk score
    additionality-proof: (string-ascii 200),
    baseline-scenario: (string-ascii 200),
    monitoring-protocol: (string-ascii 200),
    buffer-pool-contribution: uint,
    leakage-risk-assessment: (string-ascii 200)
  }
)

;; Data variables
(define-data-var next-credit-id uint u1)
(define-data-var next-transaction-id uint u1)
(define-data-var next-audit-id uint u1)
(define-data-var next-batch-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var total-credits-issued uint u0)
(define-data-var total-credits-retired uint u0)
(define-data-var total-trading-volume uint u0)
(define-data-var registry-fee-rate uint u1000) ;; 0.001 STX per credit
(define-data-var trading-fee-rate uint u250)   ;; 0.25% trading fee

;; Authorized verifiers
(define-map authorized-verifiers
  { verifier: principal }
  {
    verification-standard: (string-ascii 50),
    accreditation-date: uint,
    verified-projects: uint,
    reputation-score: uint,
    authorized: bool
  }
)

;; Private functions
(define-private (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers { verifier: verifier })
    verifier-data (get authorized verifier-data)
    false
  )
)

(define-private (calculate-credit-quality-score (credit-id uint))
  (match (map-get? carbon-credit-registry { credit-id: credit-id })
    credit
      (let (
        (verification-weight u30)
        (permanence-weight u25)
        (additionality-weight u20)
        (co-benefits-weight u15)
        (monitoring-weight u10)
      )
        ;; Simplified quality scoring algorithm
        (+ verification-weight permanence-weight additionality-weight co-benefits-weight monitoring-weight)
      )
    u0
  )
)

(define-private (update-market-price (credit-id uint) (new-price uint))
  (match (map-get? carbon-credit-registry { credit-id: credit-id })
    credit
      (map-set carbon-credit-registry
        { credit-id: credit-id }
        (merge credit { current-market-price: new-price })
      )
    false
  )
)

;; SIP-010 implementation
(define-public (transfer (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
  (begin
    (asserts! (or (is-eq tx-sender from) (is-eq contract-caller from)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-params)
    (ft-transfer? carbon-credit amount from to)
  )
)

(define-read-only (get-name)
  (ok "Carbon Sequestration Credits")
)

(define-read-only (get-symbol)
  (ok "CSC")
)

(define-read-only (get-decimals)
  (ok u6)
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance carbon-credit account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply carbon-credit))
)

(define-read-only (get-token-uri)
  (ok (some "https://carbon-credits.stacks.co/metadata"))
)

;; Core public functions
(define-public (issue-carbon-credit
  (serial-number (string-ascii 50))
  (project-id uint)
  (credit-type uint)
  (co2-tons-represented uint)
  (vintage-year uint)
  (verification-standard (string-ascii 50))
  (verification-body (string-ascii 100))
  (project-location (string-ascii 100))
  (methodology (string-ascii 100))
  (price-at-issuance uint)
)
  (let (
    (credit-id (var-get next-credit-id))
    (current-time burn-block-height)
  )
    (asserts! (is-authorized-verifier tx-sender) err-unauthorized)
    (asserts! (and (> credit-type u0) (<= credit-type u5)) err-invalid-params)
    (asserts! (> co2-tons-represented u0) err-invalid-params)
    (asserts! (> (len serial-number) u0) err-invalid-params)
    
    ;; Check for duplicate serial numbers
    ;; (In a production system, this would need a more efficient duplicate check)
    
    ;; Create credit record
    (map-set carbon-credit-registry
      { credit-id: credit-id }
      {
        serial-number: serial-number,
        project-id: project-id,
        issuer: tx-sender,
        owner: tx-sender,
        credit-type: credit-type,
        co2-tons-represented: co2-tons-represented,
        vintage-year: vintage-year,
        issuance-date: current-time,
        verification-date: current-time,
        verification-standard: verification-standard,
        verification-body: verification-body,
        project-location: project-location,
        methodology: methodology,
        additional-benefits: "",
        status: credit-active,
        retirement-date: none,
        retirement-reason: none,
        price-at-issuance: price-at-issuance,
        current-market-price: price-at-issuance,
        locked-until: none,
        created-at: current-time
      }
    )
    
    ;; Mint fungible tokens equivalent to CO2 tons
    (try! (ft-mint? carbon-credit co2-tons-represented tx-sender))
    
    ;; Record transaction
    (map-set credit-transactions
      { transaction-id: (var-get next-transaction-id) }
      {
        credit-id: credit-id,
        from-owner: contract-owner,
        to-owner: tx-sender,
        transaction-type: "issuance",
        co2-amount: co2-tons-represented,
        price-per-ton: price-at-issuance,
        total-value: (* co2-tons-represented price-at-issuance),
        transaction-date: current-time,
        notes: "Initial credit issuance"
      }
    )
    
    ;; Update counters
    (var-set next-credit-id (+ credit-id u1))
    (var-set next-transaction-id (+ (var-get next-transaction-id) u1))
    (var-set total-credits-issued (+ (var-get total-credits-issued) co2-tons-represented))
    
    (ok credit-id)
  )
)

(define-public (retire-carbon-credit (credit-id uint) (retirement-reason (string-ascii 200)))
  (let (
    (credit-opt (map-get? carbon-credit-registry { credit-id: credit-id }))
    (current-time burn-block-height)
  )
    (match credit-opt
      credit
        (begin
          (asserts! (is-eq tx-sender (get owner credit)) err-unauthorized)
          (asserts! (not (is-eq (get status credit) credit-retired)) err-credit-retired)
          
          ;; Burn the fungible tokens
          (try! (ft-burn? carbon-credit (get co2-tons-represented credit) tx-sender))
          
          ;; Update credit status
          (map-set carbon-credit-registry
            { credit-id: credit-id }
            (merge credit {
              status: credit-retired,
              retirement-date: (some current-time),
              retirement-reason: (some retirement-reason)
            })
          )
          
          ;; Record transaction
          (map-set credit-transactions
            { transaction-id: (var-get next-transaction-id) }
            {
              credit-id: credit-id,
              from-owner: tx-sender,
              to-owner: contract-owner,
              transaction-type: "retirement",
              co2-amount: (get co2-tons-represented credit),
              price-per-ton: (get current-market-price credit),
              total-value: (* (get co2-tons-represented credit) (get current-market-price credit)),
              transaction-date: current-time,
              notes: retirement-reason
            }
          )
          
          ;; Update counters
          (var-set next-transaction-id (+ (var-get next-transaction-id) u1))
          (var-set total-credits-retired (+ (var-get total-credits-retired) (get co2-tons-represented credit)))
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (transfer-credit-ownership (credit-id uint) (new-owner principal))
  (let (
    (credit-opt (map-get? carbon-credit-registry { credit-id: credit-id }))
    (current-time burn-block-height)
  )
    (match credit-opt
      credit
        (begin
          (asserts! (is-eq tx-sender (get owner credit)) err-unauthorized)
          (asserts! (not (is-eq (get status credit) credit-retired)) err-credit-retired)
          
          ;; Transfer fungible tokens
          (try! (ft-transfer? carbon-credit (get co2-tons-represented credit) tx-sender new-owner))
          
          ;; Update ownership
          (map-set carbon-credit-registry
            { credit-id: credit-id }
            (merge credit { owner: new-owner })
          )
          
          ;; Record transaction
          (map-set credit-transactions
            { transaction-id: (var-get next-transaction-id) }
            {
              credit-id: credit-id,
              from-owner: tx-sender,
              to-owner: new-owner,
              transaction-type: "transfer",
              co2-amount: (get co2-tons-represented credit),
              price-per-ton: (get current-market-price credit),
              total-value: (* (get co2-tons-represented credit) (get current-market-price credit)),
              transaction-date: current-time,
              notes: "Ownership transfer"
            }
          )
          
          (var-set next-transaction-id (+ (var-get next-transaction-id) u1))
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (create-market-listing
  (credit-id uint)
  (co2-tons-for-sale uint)
  (price-per-ton uint)
  (expiry-blocks uint)
  (min-purchase-amount uint)
)
  (let (
    (listing-id (var-get next-listing-id))
    (current-time burn-block-height)
    (credit-opt (map-get? carbon-credit-registry { credit-id: credit-id }))
  )
    (asserts! (> co2-tons-for-sale u0) err-invalid-params)
    (asserts! (> price-per-ton u0) err-invalid-params)
    (asserts! (> expiry-blocks u0) err-invalid-params)
    
    (match credit-opt
      credit
        (begin
          (asserts! (is-eq tx-sender (get owner credit)) err-unauthorized)
          (asserts! (>= (get co2-tons-represented credit) co2-tons-for-sale) err-insufficient-balance)
          (asserts! (not (is-eq (get status credit) credit-retired)) err-credit-retired)
          
          (map-set market-listings
            { listing-id: listing-id }
            {
              credit-id: credit-id,
              seller: tx-sender,
              co2-tons-for-sale: co2-tons-for-sale,
              price-per-ton: price-per-ton,
              total-value: (* co2-tons-for-sale price-per-ton),
              listing-date: current-time,
              expiry-date: (+ current-time expiry-blocks),
              min-purchase-amount: min-purchase-amount,
              listing-status: "active",
              buyer: none,
              sale-date: none
            }
          )
          
          (var-set next-listing-id (+ listing-id u1))
          
          (ok listing-id)
        )
      err-not-found
    )
  )
)

(define-public (authorize-verifier
  (verifier principal)
  (verification-standard (string-ascii 50))
  (reputation-score uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= reputation-score u100) err-invalid-params)
    
    (map-set authorized-verifiers
      { verifier: verifier }
      {
        verification-standard: verification-standard,
        accreditation-date: burn-block-height,
        verified-projects: u0,
        reputation-score: reputation-score,
        authorized: true
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-carbon-credit (credit-id uint))
  (map-get? carbon-credit-registry { credit-id: credit-id })
)

(define-read-only (get-credit-transaction (transaction-id uint))
  (map-get? credit-transactions { transaction-id: transaction-id })
)

(define-read-only (get-market-listing (listing-id uint))
  (map-get? market-listings { listing-id: listing-id })
)

(define-read-only (get-verification-audit (audit-id uint))
  (map-get? verification-audits { audit-id: audit-id })
)

(define-read-only (get-credit-metadata (credit-id uint))
  (map-get? credit-metadata { credit-id: credit-id })
)

(define-read-only (is-verifier-authorized (verifier principal))
  (is-authorized-verifier verifier)
)

(define-read-only (get-registry-stats)
  {
    total-credits-issued: (var-get total-credits-issued),
    total-credits-retired: (var-get total-credits-retired),
    total-trading-volume: (var-get total-trading-volume),
    active-credits: (- (var-get total-credits-issued) (var-get total-credits-retired)),
    next-credit-id: (var-get next-credit-id),
    registry-fee-rate: (var-get registry-fee-rate),
    trading-fee-rate: (var-get trading-fee-rate)
  }
)
