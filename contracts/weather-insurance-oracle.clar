;; Weather Insurance Oracle Contract
;; Provide automated crop insurance payouts based on weather conditions,
;; verify climate data, calculate coverage amounts, manage premium payments,
;; and ensure farmer protection

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-UNAUTHORIZED (err u104))
(define-constant ERR-POLICY-EXPIRED (err u105))
(define-constant ERR-CLAIM-PERIOD-OVER (err u106))
(define-constant ERR-INSUFFICIENT-PREMIUM (err u107))
(define-constant ERR-ALREADY-CLAIMED (err u108))
(define-constant ERR-CONDITIONS-NOT-MET (err u109))

;; Weather thresholds for claims
(define-constant DROUGHT-RAINFALL-THRESHOLD u200) ;; 2 inches in 30 days
(define-constant FLOOD-RAINFALL-THRESHOLD u800) ;; 8 inches in 24 hours
(define-constant FROST-TEMPERATURE-THRESHOLD u320) ;; 32F
(define-constant HAIL-SIZE-THRESHOLD u100) ;; 1 inch diameter
(define-constant WIND-SPEED-THRESHOLD u600) ;; 60 mph
(define-constant HEAT-TEMPERATURE-THRESHOLD u1050) ;; 105F for 3+ days

;; Insurance parameters
(define-constant BASE-PREMIUM-RATE u300) ;; 3% of coverage amount
(define-constant MAX-COVERAGE-PER-ACRE u2000) ;; $2000 per acre
(define-constant MIN-COVERAGE-PER-ACRE u500) ;; $500 per acre
(define-constant CLAIM-PROCESSING-FEE u2500) ;; $25 processing fee
(define-constant MAX-PAYOUT-PERCENTAGE u90) ;; Maximum 90% payout

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var insurance-pool-balance uint u10000000) ;; $100K initial pool
(define-data-var oracle-operators uint u0)
(define-data-var weather-data-sources uint u0)

;; Data Maps
(define-map insurance-policies
  { policy-id: uint }
  {
    farmer: principal,
    farm-location: (string-ascii 50),
    crop-type: (string-ascii 20),
    insured-acres: uint,
    coverage-per-acre: uint, ;; dollars
    total-coverage: uint,
    premium-paid: uint,
    policy-start: uint, ;; block height
    policy-end: uint,
    coverage-types: (list 5 (string-ascii 20)), ;; drought, flood, frost, hail, wind
    risk-level: uint, ;; 1-10 (10 = highest risk)
    deductible: uint, ;; percentage
    status: (string-ascii 20), ;; active, expired, cancelled, claimed
    claims-count: uint
  }
)

(define-map weather-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-type: (string-ascii 20), ;; drought, flood, frost, hail, wind, heat
    affected-acres: uint,
    loss-percentage: uint, ;; 0-100
    claim-amount: uint,
    supporting-data: (list 5 (string-ascii 100)), ;; URLs or data hashes
    claim-date: uint,
    weather-event-start: uint,
    weather-event-end: uint,
    verification-status: (string-ascii 20), ;; pending, verified, denied, paid
    payout-amount: uint,
    processed-date: (optional uint),
    verifier: (optional principal)
  }
)

(define-map weather-stations
  { station-id: (string-ascii 20) }
  {
    location: (string-ascii 50),
    latitude: int, ;; * 1000000
    longitude: int, ;; * 1000000
    elevation: uint, ;; feet
    operator: principal,
    verification-status: (string-ascii 20), ;; verified, pending, suspended
    data-quality-score: uint, ;; 0-100
    last-report: uint,
    total-reports: uint,
    active: bool
  }
)

(define-map weather-observations
  { station-id: (string-ascii 20), timestamp: uint }
  {
    temperature-max: uint, ;; Fahrenheit * 10
    temperature-min: uint,
    precipitation: uint, ;; inches * 100
    wind-speed-max: uint, ;; mph * 10
    humidity-avg: uint, ;; percentage
    barometric-pressure: uint, ;; inches * 100
    hail-size: uint, ;; inches * 10
    frost-occurred: bool,
    heat-index: uint, ;; Fahrenheit * 10
    reporter: principal,
    verified: bool
  }
)

(define-map risk-assessments
  { location: (string-ascii 50), crop-type: (string-ascii 20) }
  {
    drought-risk: uint, ;; 0-100
    flood-risk: uint,
    frost-risk: uint,
    hail-risk: uint,
    wind-risk: uint,
    heat-risk: uint,
    overall-risk-score: uint, ;; weighted average
    historical-claims-ratio: uint, ;; claims per 100 policies
    last-updated: uint,
    data-years: uint
  }
)

(define-map authorized-oracles
  { oracle: principal }
  {
    oracle-type: (string-ascii 30), ;; weather-station, satellite, government
    verification-level: uint, ;; 1-5 (5 = highest)
    active-since: uint,
    reports-submitted: uint,
    accuracy-score: uint, ;; 0-100
    last-active: uint
  }
)

;; Private Functions
(define-private (calculate-premium
  (coverage-amount uint)
  (risk-score uint)
  (coverage-types-count uint)
)
  (let (
    (base-premium (/ (* coverage-amount BASE-PREMIUM-RATE) u10000))
    (risk-multiplier (+ u100 (* risk-score u5))) ;; 1.00 to 1.50 multiplier
    (coverage-multiplier (+ u100 (* coverage-types-count u10)))
    (adjusted-premium (/ (* base-premium risk-multiplier) u100))
  )
    (/ (* adjusted-premium coverage-multiplier) u100)
  )
)

(define-private (validate-weather-condition
  (claim-type (string-ascii 20))
  (weather-data (tuple (temperature-max uint) (temperature-min uint) (precipitation uint) (wind-speed-max uint) (hail-size uint)))
)
  (if (is-eq claim-type "drought")
    (< (get precipitation weather-data) DROUGHT-RAINFALL-THRESHOLD)
    (if (is-eq claim-type "flood")
      (> (get precipitation weather-data) FLOOD-RAINFALL-THRESHOLD)
      (if (is-eq claim-type "frost")
        (< (get temperature-min weather-data) FROST-TEMPERATURE-THRESHOLD)
        (if (is-eq claim-type "hail")
          (> (get hail-size weather-data) HAIL-SIZE-THRESHOLD)
          (if (is-eq claim-type "wind")
            (> (get wind-speed-max weather-data) WIND-SPEED-THRESHOLD)
            (if (is-eq claim-type "heat")
              (> (get temperature-max weather-data) HEAT-TEMPERATURE-THRESHOLD)
              false)))))))

(define-private (calculate-claim-payout
  (coverage-amount uint)
  (loss-percentage uint)
  (deductible uint)
)
  (let (
    (loss-amount (/ (* coverage-amount loss-percentage) u100))
    (deductible-amount (/ (* loss-amount deductible) u100))
    (net-loss (- loss-amount deductible-amount))
    (max-payout (/ (* coverage-amount MAX-PAYOUT-PERCENTAGE) u100))
  )
    (if (> net-loss max-payout) max-payout net-loss)
  )
)

(define-private (update-risk-assessment
  (location (string-ascii 50))
  (crop-type (string-ascii 20))
  (claim-type (string-ascii 20))
)
  (let (
    (current-assessment (default-to 
      { drought-risk: u25, flood-risk: u25, frost-risk: u25, hail-risk: u25,
        wind-risk: u25, heat-risk: u25, overall-risk-score: u25,
        historical-claims-ratio: u5, last-updated: burn-block-height, data-years: u1 }
      (map-get? risk-assessments { location: location, crop-type: crop-type })))
    (updated-risk (if (is-eq claim-type "drought")
                   (merge current-assessment { drought-risk: (+ (get drought-risk current-assessment) u5) })
                   (if (is-eq claim-type "flood")
                     (merge current-assessment { flood-risk: (+ (get flood-risk current-assessment) u5) })
                     current-assessment)))
  )
    (map-set risk-assessments
      { location: location, crop-type: crop-type }
      (merge updated-risk {
        last-updated: burn-block-height,
        historical-claims-ratio: (+ (get historical-claims-ratio updated-risk) u1)
      })
    )
  )
)

;; Public Functions

;; Purchase insurance policy
(define-public (purchase-policy
  (farm-location (string-ascii 50))
  (crop-type (string-ascii 20))
  (insured-acres uint)
  (coverage-per-acre uint)
  (coverage-types (list 5 (string-ascii 20)))
  (policy-duration-days uint)
)
  (let (
    (policy-id (var-get next-policy-id))
    (caller tx-sender)
    (total-coverage (* insured-acres coverage-per-acre))
    (risk-assessment (default-to 
      { drought-risk: u25, flood-risk: u25, frost-risk: u25, hail-risk: u25,
        wind-risk: u25, heat-risk: u25, overall-risk-score: u25,
        historical-claims-ratio: u5, last-updated: u0, data-years: u1 }
      (map-get? risk-assessments { location: farm-location, crop-type: crop-type })))
    (risk-score (get overall-risk-score risk-assessment))
    (premium-amount (calculate-premium total-coverage risk-score (len coverage-types)))
    (policy-end (+ burn-block-height (* policy-duration-days u144))) ;; Approximate blocks per day
  )
    (asserts! (> insured-acres u0) ERR-INVALID-AMOUNT)
    (asserts! (>= coverage-per-acre MIN-COVERAGE-PER-ACRE) ERR-INVALID-AMOUNT)
    (asserts! (<= coverage-per-acre MAX-COVERAGE-PER-ACRE) ERR-INVALID-AMOUNT)
    (asserts! (> policy-duration-days u0) ERR-INVALID-AMOUNT)
    (asserts! (<= policy-duration-days u365) ERR-INVALID-AMOUNT)
    
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        farmer: caller,
        farm-location: farm-location,
        crop-type: crop-type,
        insured-acres: insured-acres,
        coverage-per-acre: coverage-per-acre,
        total-coverage: total-coverage,
        premium-paid: premium-amount,
        policy-start: burn-block-height,
        policy-end: policy-end,
        coverage-types: coverage-types,
        risk-level: risk-score,
        deductible: u10, ;; 10% default deductible
        status: "active",
        claims-count: u0
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) premium-amount))
    (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) premium-amount))
    
    (ok { policy-id: policy-id, premium-amount: premium-amount })
  )
)

;; Submit weather insurance claim
(define-public (submit-claim
  (policy-id uint)
  (claim-type (string-ascii 20))
  (affected-acres uint)
  (loss-percentage uint)
  (weather-event-start uint)
  (weather-event-end uint)
  (supporting-data (list 5 (string-ascii 100)))
)
  (let (
    (claim-id (var-get next-claim-id))
    (caller tx-sender)
    (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) ERR-NOT-FOUND))
    (claim-amount (/ (* (get total-coverage policy) loss-percentage) u100))
  )
    (asserts! (is-eq caller (get farmer policy)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status policy) "active") ERR-POLICY-EXPIRED)
    (asserts! (< burn-block-height (get policy-end policy)) ERR-POLICY-EXPIRED)
    (asserts! (<= affected-acres (get insured-acres policy)) ERR-INVALID-AMOUNT)
    (asserts! (<= loss-percentage u100) ERR-INVALID-AMOUNT)
    (asserts! (< weather-event-start weather-event-end) ERR-INVALID-AMOUNT)
    
    ;; Verify claim type is covered
    (asserts! (is-some (index-of (get coverage-types policy) claim-type)) ERR-CONDITIONS-NOT-MET)
    
    (map-set weather-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: caller,
        claim-type: claim-type,
        affected-acres: affected-acres,
        loss-percentage: loss-percentage,
        claim-amount: claim-amount,
        supporting-data: supporting-data,
        claim-date: burn-block-height,
        weather-event-start: weather-event-start,
        weather-event-end: weather-event-end,
        verification-status: "pending",
        payout-amount: u0,
        processed-date: none,
        verifier: none
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Verify and process claim (oracle only)
(define-public (process-claim
  (claim-id uint)
  (verification-result bool)
  (verified-loss-percentage uint)
  (weather-data-hash (string-ascii 64))
)
  (let (
    (caller tx-sender)
    (claim (unwrap! (map-get? weather-claims { claim-id: claim-id }) ERR-NOT-FOUND))
    (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) ERR-NOT-FOUND))
    (oracle-auth (map-get? authorized-oracles { oracle: caller }))
  )
    (asserts! (is-some oracle-auth) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get verification-status claim) "pending") ERR-ALREADY-CLAIMED)
    (asserts! (<= verified-loss-percentage u100) ERR-INVALID-AMOUNT)
    
    (if verification-result
      (let (
        (payout-amount (calculate-claim-payout
                        (get total-coverage policy)
                        verified-loss-percentage
                        (get deductible policy)))
      )
        ;; Approve and pay claim
        (map-set weather-claims
          { claim-id: claim-id }
          (merge claim {
            verification-status: "paid",
            payout-amount: payout-amount,
            processed-date: (some burn-block-height),
            verifier: (some caller),
            loss-percentage: verified-loss-percentage
          })
        )
        
        ;; Update policy claims count
        (map-set insurance-policies
          { policy-id: (get policy-id claim) }
          (merge policy {
            claims-count: (+ (get claims-count policy) u1)
          })
        )
        
        ;; Update balances
        (var-set total-claims-paid (+ (var-get total-claims-paid) payout-amount))
        (var-set insurance-pool-balance (- (var-get insurance-pool-balance) payout-amount))
        
        ;; Update risk assessment
        (update-risk-assessment (get farm-location policy) (get crop-type policy) (get claim-type claim))
        
        (ok payout-amount)
      )
      (begin
        ;; Deny claim
        (map-set weather-claims
          { claim-id: claim-id }
          (merge claim {
            verification-status: "denied",
            processed-date: (some burn-block-height),
            verifier: (some caller)
          })
        )
        (ok u0)
      )
    )
  )
)

;; Register weather station
(define-public (register-weather-station
  (station-id (string-ascii 20))
  (location (string-ascii 50))
  (latitude int)
  (longitude int)
  (elevation uint)
)
  (let (
    (caller tx-sender)
  )
    (asserts! (is-none (map-get? weather-stations { station-id: station-id })) ERR-ALREADY-EXISTS)
    
    (map-set weather-stations
      { station-id: station-id }
      {
        location: location,
        latitude: latitude,
        longitude: longitude,
        elevation: elevation,
        operator: caller,
        verification-status: "pending",
        data-quality-score: u75, ;; Starting score
        last-report: burn-block-height,
        total-reports: u0,
        active: true
      }
    )
    
    (var-set weather-data-sources (+ (var-get weather-data-sources) u1))
    (ok true)
  )
)

;; Submit weather observation
(define-public (submit-weather-observation
  (station-id (string-ascii 20))
  (temperature-max uint)
  (temperature-min uint)
  (precipitation uint)
  (wind-speed-max uint)
  (humidity-avg uint)
  (hail-size uint)
  (frost-occurred bool)
)
  (let (
    (caller tx-sender)
    (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq caller (get operator station)) ERR-UNAUTHORIZED)
    (asserts! (get active station) ERR-UNAUTHORIZED)
    (asserts! (<= humidity-avg u100) ERR-INVALID-AMOUNT)
    (asserts! (< temperature-min temperature-max) ERR-INVALID-AMOUNT)
    
    (map-set weather-observations
      { station-id: station-id, timestamp: burn-block-height }
      {
        temperature-max: temperature-max,
        temperature-min: temperature-min,
        precipitation: precipitation,
        wind-speed-max: wind-speed-max,
        humidity-avg: humidity-avg,
        barometric-pressure: u3000, ;; Default value
        hail-size: hail-size,
        frost-occurred: frost-occurred,
        heat-index: (if (> temperature-max u900) temperature-max u0),
        reporter: caller,
        verified: false
      }
    )
    
    ;; Update station statistics
    (map-set weather-stations
      { station-id: station-id }
      (merge station {
        last-report: burn-block-height,
        total-reports: (+ (get total-reports station) u1)
      })
    )
    
    (ok true)
  )
)

;; Authorize oracle (owner only)
(define-public (authorize-oracle
  (oracle-address principal)
  (oracle-type (string-ascii 30))
  (verification-level uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= verification-level u5) ERR-INVALID-AMOUNT)
    
    (map-set authorized-oracles
      { oracle: oracle-address }
      {
        oracle-type: oracle-type,
        verification-level: verification-level,
        active-since: burn-block-height,
        reports-submitted: u0,
        accuracy-score: u90, ;; Starting score
        last-active: burn-block-height
      }
    )
    
    (var-set oracle-operators (+ (var-get oracle-operators) u1))
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? weather-claims { claim-id: claim-id })
)

(define-read-only (get-weather-station (station-id (string-ascii 20)))
  (map-get? weather-stations { station-id: station-id })
)

(define-read-only (get-weather-observation (station-id (string-ascii 20)) (timestamp uint))
  (map-get? weather-observations { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-risk-assessment (location (string-ascii 50)) (crop-type (string-ascii 20)))
  (map-get? risk-assessments { location: location, crop-type: crop-type })
)

(define-read-only (get-oracle-info (oracle principal))
  (map-get? authorized-oracles { oracle: oracle })
)

(define-read-only (get-insurance-stats)
  {
    total-policies: (- (var-get next-policy-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    premiums-collected: (var-get total-premiums-collected),
    claims-paid: (var-get total-claims-paid),
    pool-balance: (var-get insurance-pool-balance),
    weather-stations: (var-get weather-data-sources),
    authorized-oracles: (var-get oracle-operators)
  }
)

(define-read-only (calculate-premium-quote
  (coverage-amount uint)
  (risk-score uint)
  (coverage-types-count uint)
)
  (calculate-premium coverage-amount risk-score coverage-types-count)
)

;; title: weather-insurance-oracle
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

