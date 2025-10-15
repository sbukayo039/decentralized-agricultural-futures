;; Crop Yield Predictor Contract
;; Predict agricultural yields using weather data and IoT sensors, manage futures contracts,
;; calculate fair pricing, track seasonal patterns, and assess production risks

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-UNAUTHORIZED (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-CONTRACT-EXPIRED (err u106))
(define-constant ERR-INSUFFICIENT-MARGIN (err u107))
(define-constant ERR-INVALID-PRICE (err u108))
(define-constant ERR-DELIVERY-PERIOD (err u109))

;; Trading and contract parameters
(define-constant MIN-CONTRACT-SIZE u1000) ;; Minimum 1000 bushels
(define-constant MAX-CONTRACT-SIZE u100000) ;; Maximum 100,000 bushels
(define-constant MARGIN-REQUIREMENT u20) ;; 20% margin requirement
(define-constant PRICE-TICK-SIZE u25) ;; $0.25 per bushel minimum price change
(define-constant MAX-DAILY-PRICE-MOVE u200) ;; $2.00 daily price limit
(define-constant CONTRACT-MONTHS u12) ;; Contracts available 12 months forward

;; Data Variables
(define-data-var next-farmer-id uint u1)
(define-data-var next-contract-id uint u1)
(define-data-var next-prediction-id uint u1)
(define-data-var base-corn-price uint u550) ;; $5.50 per bushel in cents
(define-data-var base-soy-price uint u1350) ;; $13.50 per bushel in cents
(define-data-var base-wheat-price uint u750) ;; $7.50 per bushel in cents
(define-data-var total-contracts-traded uint u0)
(define-data-var platform-fee-rate uint u50) ;; 0.5% fee in basis points

;; Data Maps
(define-map registered-farmers
  { farmer-id: uint }
  {
    owner: principal,
    farm-name: (string-ascii 50),
    location: (string-ascii 50), ;; State/region
    total-acres: uint,
    primary-crops: (list 5 (string-ascii 20)),
    verification-status: (string-ascii 20), ;; verified, pending, unverified
    total-contracts: uint,
    reputation-score: uint, ;; 0-100
    years-farming: uint,
    organic-certified: bool,
    created-at: uint
  }
)

(define-map crop-predictions
  { prediction-id: uint }
  {
    farmer-id: uint,
    crop-type: (string-ascii 20), ;; corn, soybeans, wheat, etc.
    planted-acres: uint,
    expected-yield: uint, ;; bushels per acre
    total-expected-production: uint, ;; total bushels
    confidence-level: uint, ;; 0-100 percentage
    weather-factors: (list 5 (string-ascii 30)),
    soil-quality-score: uint, ;; 0-100
    irrigation-available: bool,
    planting-date: uint,
    expected-harvest-date: uint,
    prediction-date: uint,
    actual-yield: (optional uint), ;; Updated after harvest
    accuracy-score: (optional uint) ;; Prediction accuracy 0-100
  }
)

(define-map futures-contracts
  { contract-id: uint }
  {
    seller: uint, ;; farmer-id
    buyer: (optional uint), ;; trader/buyer farmer-id
    crop-type: (string-ascii 20),
    contract-size: uint, ;; bushels
    price-per-bushel: uint, ;; price in cents
    total-value: uint, ;; total contract value
    delivery-month: uint, ;; month for delivery (1-12)
    delivery-year: uint,
    margin-seller: uint, ;; seller margin deposited
    margin-buyer: uint, ;; buyer margin deposited
    contract-status: (string-ascii 20), ;; open, matched, delivered, settled
    created-at: uint,
    matched-at: (optional uint),
    settled-at: (optional uint),
    quality-grade: (string-ascii 10), ;; A, B, C grade
    delivery-location: (string-ascii 50)
  }
)

(define-map weather-data
  { location: (string-ascii 50), date: uint }
  {
    temperature-high: uint, ;; Fahrenheit * 10
    temperature-low: uint,
    rainfall: uint, ;; inches * 100
    humidity: uint, ;; percentage
    wind-speed: uint, ;; mph * 10
    soil-moisture: uint, ;; percentage
    growing-degree-days: uint,
    drought-index: uint, ;; 0-100 (100 = severe drought)
    frost-risk: bool,
    recorded-by: principal
  }
)

(define-map seasonal-patterns
  { crop-type: (string-ascii 20), location: (string-ascii 50) }
  {
    historical-avg-yield: uint, ;; bushels per acre
    best-year-yield: uint,
    worst-year-yield: uint,
    optimal-planting-window: (string-ascii 30), ;; "April 15 - May 15"
    optimal-harvest-window: (string-ascii 30),
    risk-factors: (list 5 (string-ascii 30)),
    years-of-data: uint,
    last-updated: uint,
    yield-variance: uint ;; Standard deviation
  }
)

(define-map market-prices
  { crop-type: (string-ascii 20), date: uint }
  {
    spot-price: uint, ;; cents per bushel
    futures-price: uint,
    volume-traded: uint,
    price-change: int, ;; change from previous day
    high-price: uint,
    low-price: uint,
    basis: int ;; difference between local and futures price
  }
)

(define-map farmer-by-owner
  { owner: principal }
  { farmer-id: uint }
)

;; Private Functions
(define-private (calculate-yield-prediction
  (base-yield uint)
  (weather-score uint)
  (soil-score uint)
  (irrigation bool)
)
  (let (
    (weather-factor (/ (* base-yield weather-score) u100))
    (soil-factor (/ (* base-yield soil-score) u100))
    (irrigation-bonus (if irrigation (/ base-yield u20) u0)) ;; 5% bonus for irrigation
  )
    (+ weather-factor soil-factor irrigation-bonus)
  )
)

(define-private (calculate-confidence-level
  (years-data uint)
  (weather-reliability uint)
  (soil-data-quality uint)
)
  (let (
    (experience-factor (if (> years-data u5) u90 (+ u50 (* years-data u8))))
    (weather-factor weather-reliability)
    (soil-factor soil-data-quality)
  )
    (/ (+ experience-factor weather-factor soil-factor) u3)
  )
)

(define-private (calculate-contract-margin
  (contract-value uint)
  (price-volatility uint)
)
  (let (
    (base-margin (/ (* contract-value MARGIN-REQUIREMENT) u100))
    (volatility-adjustment (/ (* base-margin price-volatility) u100))
  )
    (+ base-margin volatility-adjustment)
  )
)

(define-private (update-farmer-reputation
  (farmer-id uint)
  (performance-score uint)
)
  (let (
    (farmer (unwrap! (map-get? registered-farmers { farmer-id: farmer-id }) false))
    (current-rep (get reputation-score farmer))
    (total-contracts (get total-contracts farmer))
    (new-rep (/ (+ (* current-rep total-contracts) performance-score) (+ total-contracts u1)))
  )
    (map-set registered-farmers
      { farmer-id: farmer-id }
      (merge farmer { 
        reputation-score: new-rep,
        total-contracts: (+ total-contracts u1)
      })
    )
    true
  )
)

;; Public Functions

;; Register as a farmer
(define-public (register-farmer
  (farm-name (string-ascii 50))
  (location (string-ascii 50))
  (total-acres uint)
  (primary-crops (list 5 (string-ascii 20)))
  (years-farming uint)
  (organic-certified bool)
)
  (let (
    (farmer-id (var-get next-farmer-id))
    (caller tx-sender)
  )
    (asserts! (is-none (map-get? farmer-by-owner { owner: caller })) ERR-ALREADY-EXISTS)
    (asserts! (> total-acres u0) ERR-INVALID-AMOUNT)
    (asserts! (> years-farming u0) ERR-INVALID-AMOUNT)
    
    (map-set registered-farmers
      { farmer-id: farmer-id }
      {
        owner: caller,
        farm-name: farm-name,
        location: location,
        total-acres: total-acres,
        primary-crops: primary-crops,
        verification-status: "pending",
        total-contracts: u0,
        reputation-score: u75, ;; Starting reputation
        years-farming: years-farming,
        organic-certified: organic-certified,
        created-at: burn-block-height
      }
    )
    
    (map-set farmer-by-owner
      { owner: caller }
      { farmer-id: farmer-id }
    )
    
    (var-set next-farmer-id (+ farmer-id u1))
    (ok farmer-id)
  )
)

;; Create crop yield prediction
(define-public (create-yield-prediction
  (crop-type (string-ascii 20))
  (planted-acres uint)
  (soil-quality-score uint)
  (irrigation-available bool)
  (planting-date uint)
  (expected-harvest-date uint)
)
  (let (
    (caller tx-sender)
    (farmer-info (unwrap! (map-get? farmer-by-owner { owner: caller }) ERR-UNAUTHORIZED))
    (farmer-id (get farmer-id farmer-info))
    (prediction-id (var-get next-prediction-id))
    ;; Get historical data for prediction
    (farmer (unwrap! (map-get? registered-farmers { farmer-id: farmer-id }) ERR-NOT-FOUND))
    (base-yield (if (is-eq crop-type "corn") u160
                 (if (is-eq crop-type "soybeans") u50
                  (if (is-eq crop-type "wheat") u60 u100)))) ;; Default yields per acre
    (predicted-yield (calculate-yield-prediction base-yield u85 soil-quality-score irrigation-available))
    (total-production (* predicted-yield planted-acres))
    (confidence (calculate-confidence-level (get years-farming farmer) u85 soil-quality-score))
  )
    (asserts! (> planted-acres u0) ERR-INVALID-AMOUNT)
    (asserts! (<= soil-quality-score u100) ERR-INVALID-AMOUNT)
    (asserts! (> expected-harvest-date planting-date) ERR-INVALID-AMOUNT)
    
    (map-set crop-predictions
      { prediction-id: prediction-id }
      {
        farmer-id: farmer-id,
        crop-type: crop-type,
        planted-acres: planted-acres,
        expected-yield: predicted-yield,
        total-expected-production: total-production,
        confidence-level: confidence,
        weather-factors: (list "temperature" "rainfall" "humidity"),
        soil-quality-score: soil-quality-score,
        irrigation-available: irrigation-available,
        planting-date: planting-date,
        expected-harvest-date: expected-harvest-date,
        prediction-date: burn-block-height,
        actual-yield: none,
        accuracy-score: none
      }
    )
    
    (var-set next-prediction-id (+ prediction-id u1))
    (ok prediction-id)
  )
)

;; Create futures contract
(define-public (create-futures-contract
  (crop-type (string-ascii 20))
  (contract-size uint)
  (price-per-bushel uint)
  (delivery-month uint)
  (delivery-year uint)
  (quality-grade (string-ascii 10))
  (delivery-location (string-ascii 50))
)
  (let (
    (caller tx-sender)
    (farmer-info (unwrap! (map-get? farmer-by-owner { owner: caller }) ERR-UNAUTHORIZED))
    (farmer-id (get farmer-id farmer-info))
    (contract-id (var-get next-contract-id))
    (total-value (* contract-size price-per-bushel))
    (required-margin (calculate-contract-margin total-value u20))
  )
    (asserts! (>= contract-size MIN-CONTRACT-SIZE) ERR-INVALID-AMOUNT)
    (asserts! (<= contract-size MAX-CONTRACT-SIZE) ERR-INVALID-AMOUNT)
    (asserts! (> price-per-bushel u0) ERR-INVALID-PRICE)
    (asserts! (<= delivery-month u12) ERR-INVALID-AMOUNT)
    (asserts! (>= delivery-year u2024) ERR-INVALID-AMOUNT)
    
    (map-set futures-contracts
      { contract-id: contract-id }
      {
        seller: farmer-id,
        buyer: none,
        crop-type: crop-type,
        contract-size: contract-size,
        price-per-bushel: price-per-bushel,
        total-value: total-value,
        delivery-month: delivery-month,
        delivery-year: delivery-year,
        margin-seller: required-margin,
        margin-buyer: u0,
        contract-status: "open",
        created-at: burn-block-height,
        matched-at: none,
        settled-at: none,
        quality-grade: quality-grade,
        delivery-location: delivery-location
      }
    )
    
    (var-set next-contract-id (+ contract-id u1))
    (var-set total-contracts-traded (+ (var-get total-contracts-traded) u1))
    (ok contract-id)
  )
)

;; Match/buy a futures contract
(define-public (buy-futures-contract (contract-id uint))
  (let (
    (caller tx-sender)
    (buyer-info (map-get? farmer-by-owner { owner: caller }))
    (contract (unwrap! (map-get? futures-contracts { contract-id: contract-id }) ERR-NOT-FOUND))
    (required-margin (get margin-seller contract))
  )
    (asserts! (is-eq (get contract-status contract) "open") ERR-INVALID-STATUS)
    (asserts! (is-none (get buyer contract)) ERR-ALREADY-EXISTS)
    
    ;; Update contract with buyer information
    (map-set futures-contracts
      { contract-id: contract-id }
      (merge contract {
        buyer: (match buyer-info
          buyer-data (some (get farmer-id buyer-data))
          none),
        margin-buyer: required-margin,
        contract-status: "matched",
        matched-at: (some burn-block-height)
      })
    )
    
    (ok true)
  )
)

;; Record weather data (authorized oracles only)
(define-public (record-weather-data
  (location (string-ascii 50))
  (temperature-high uint)
  (temperature-low uint)
  (rainfall uint)
  (humidity uint)
  (soil-moisture uint)
  (growing-degree-days uint)
)
  (let (
    (caller tx-sender)
    (current-date (/ burn-block-height u144)) ;; Approximate day
  )
    ;; For now, allow any caller - in production, restrict to authorized oracles
    (asserts! (<= humidity u100) ERR-INVALID-AMOUNT)
    (asserts! (<= soil-moisture u100) ERR-INVALID-AMOUNT)
    
    (map-set weather-data
      { location: location, date: current-date }
      {
        temperature-high: temperature-high,
        temperature-low: temperature-low,
        rainfall: rainfall,
        humidity: humidity,
        wind-speed: u0, ;; Can be added later
        soil-moisture: soil-moisture,
        growing-degree-days: growing-degree-days,
        drought-index: (if (< rainfall u50) u75 u25), ;; Simple drought calculation
        frost-risk: (< temperature-low u320), ;; 32F = frost risk
        recorded-by: caller
      }
    )
    (ok true)
  )
)

;; Update actual yield (after harvest)
(define-public (update-actual-yield (prediction-id uint) (actual-yield-per-acre uint))
  (let (
    (caller tx-sender)
    (prediction (unwrap! (map-get? crop-predictions { prediction-id: prediction-id }) ERR-NOT-FOUND))
    (farmer-id (get farmer-id prediction))
    (farmer (unwrap! (map-get? registered-farmers { farmer-id: farmer-id }) ERR-NOT-FOUND))
    (expected-yield (get expected-yield prediction))
    (accuracy (if (> expected-yield actual-yield-per-acre)
                (/ (* actual-yield-per-acre u100) expected-yield)
                (/ (* expected-yield u100) actual-yield-per-acre)))
  )
    (asserts! (is-eq caller (get owner farmer)) ERR-UNAUTHORIZED)
    (asserts! (> actual-yield-per-acre u0) ERR-INVALID-AMOUNT)
    
    ;; Update prediction with actual results
    (map-set crop-predictions
      { prediction-id: prediction-id }
      (merge prediction {
        actual-yield: (some actual-yield-per-acre),
        accuracy-score: (some accuracy)
      })
    )
    
    ;; Update farmer reputation based on prediction accuracy
    (update-farmer-reputation farmer-id accuracy)
    (ok accuracy)
  )
)

;; Settle futures contract (delivery)
(define-public (settle-contract (contract-id uint) (delivered-quantity uint) (quality-verified bool))
  (let (
    (caller tx-sender)
    (contract (unwrap! (map-get? futures-contracts { contract-id: contract-id }) ERR-NOT-FOUND))
    (seller-id (get seller contract))
    (seller (unwrap! (map-get? registered-farmers { farmer-id: seller-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq caller (get owner seller)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get contract-status contract) "matched") ERR-INVALID-STATUS)
    (asserts! (<= delivered-quantity (get contract-size contract)) ERR-INVALID-AMOUNT)
    
    ;; Update contract as settled
    (map-set futures-contracts
      { contract-id: contract-id }
      (merge contract {
        contract-status: "settled",
        settled-at: (some burn-block-height)
      })
    )
    
    ;; Calculate performance score based on delivery
    (let (
      (delivery-performance (/ (* delivered-quantity u100) (get contract-size contract)))
      (quality-bonus (if quality-verified u10 u0))
      (total-score (+ delivery-performance quality-bonus))
    )
      (update-farmer-reputation seller-id total-score)
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-farmer (farmer-id uint))
  (map-get? registered-farmers { farmer-id: farmer-id })
)

(define-read-only (get-farmer-by-owner (owner principal))
  (map-get? farmer-by-owner { owner: owner })
)

(define-read-only (get-crop-prediction (prediction-id uint))
  (map-get? crop-predictions { prediction-id: prediction-id })
)

(define-read-only (get-futures-contract (contract-id uint))
  (map-get? futures-contracts { contract-id: contract-id })
)

(define-read-only (get-weather-data (location (string-ascii 50)) (date uint))
  (map-get? weather-data { location: location, date: date })
)

(define-read-only (get-seasonal-pattern (crop-type (string-ascii 20)) (location (string-ascii 50)))
  (map-get? seasonal-patterns { crop-type: crop-type, location: location })
)

(define-read-only (get-market-price (crop-type (string-ascii 20)) (date uint))
  (map-get? market-prices { crop-type: crop-type, date: date })
)

(define-read-only (get-platform-stats)
  {
    total-farmers: (- (var-get next-farmer-id) u1),
    total-predictions: (- (var-get next-prediction-id) u1),
    total-contracts: (- (var-get next-contract-id) u1),
    contracts-traded: (var-get total-contracts-traded),
    corn-price: (var-get base-corn-price),
    soy-price: (var-get base-soy-price),
    wheat-price: (var-get base-wheat-price)
  }
)

;; title: crop-yield-predictor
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

