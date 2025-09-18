;; Weather Energy Oracle Contract
;; Solar irradiance and wind speed data integration for energy output prediction

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DATA (err u101))
(define-constant ERR_DATA_NOT_FOUND (err u102))
(define-constant ERR_STALE_DATA (err u103))

;; Maximum age of weather data in blocks (24 hours ~ 144 blocks)
(define-constant MAX_DATA_AGE u144)

;; Data Maps
(define-map weather-stations 
  { station-id: (string-ascii 32) }
  { 
    location: (string-ascii 64),
    latitude: int,
    longitude: int,
    active: bool,
    registered-at: uint
  }
)

(define-map solar-irradiance-data
  { station-id: (string-ascii 32), timestamp: uint }
  {
    irradiance: uint, ;; W/m2
    temperature: int, ;; Celsius * 100
    cloud-cover: uint, ;; Percentage
    recorded-at-block: uint
  }
)

(define-map wind-speed-data
  { station-id: (string-ascii 32), timestamp: uint }
  {
    wind-speed: uint, ;; m/s * 100
    wind-direction: uint, ;; Degrees
    gust-speed: uint, ;; m/s * 100
    recorded-at-block: uint
  }
)

(define-map energy-predictions
  { station-id: (string-ascii 32), prediction-date: uint }
  {
    predicted-solar-output: uint, ;; kWh
    predicted-wind-output: uint, ;; kWh
    confidence-level: uint, ;; Percentage
    created-at-block: uint
  }
)

;; Data Variables
(define-data-var total-stations uint u0)
(define-data-var oracle-operators (list 10 principal) (list))

;; Private Functions
(define-private (is-authorized-operator (operator principal))
  (or 
    (is-eq operator CONTRACT_OWNER)
    (is-some (index-of (var-get oracle-operators) operator))
  )
)

(define-private (is-data-fresh (recorded-block uint))
  (<= (- stacks-block-height recorded-block) MAX_DATA_AGE)
)

(define-private (calculate-solar-prediction (irradiance uint) (temperature int) (cloud-cover uint))
  ;; Simplified solar output calculation
  ;; Real implementation would use more sophisticated models
  (let (
    (temp-factor (if (> temperature 2500) ;; 25C
      (- u100 (/ (- (to-uint temperature) u2500) u50))
      u100))
    (cloud-factor (- u100 cloud-cover))
    (base-output (/ (* irradiance u8) u1000)) ;; Simplified conversion
  )
    (/ (* (* base-output temp-factor) cloud-factor) u10000)
  )
)

(define-private (calculate-wind-prediction (wind-speed uint))
  ;; Simplified wind output calculation using cubic relationship
  ;; Power = 0.5 * air-density * area * velocity^3 * efficiency
  (let (
    (velocity-cubed (* (* wind-speed wind-speed) wind-speed))
    (power-factor (/ velocity-cubed u1000000)) ;; Scaling factor
  )
    (if (< wind-speed u300) ;; Below cut-in speed (3 m/s)
      u0
      (if (> wind-speed u2500) ;; Above cut-out speed (25 m/s)
        u0
        power-factor))
  )
)

;; Public Functions
(define-public (register-weather-station (station-id (string-ascii 32)) (location (string-ascii 64)) (latitude int) (longitude int))
  (begin
    (asserts! (is-authorized-operator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? weather-stations { station-id: station-id })) ERR_INVALID_DATA)
    
    (map-set weather-stations 
      { station-id: station-id }
      {
        location: location,
        latitude: latitude,
        longitude: longitude,
        active: true,
        registered-at: stacks-block-height
      }
    )
    
    (var-set total-stations (+ (var-get total-stations) u1))
    (ok true)
  )
)

(define-public (update-solar-data (station-id (string-ascii 32)) (timestamp uint) (irradiance uint) (temperature int) (cloud-cover uint))
  (begin
    (asserts! (is-authorized-operator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? weather-stations { station-id: station-id })) ERR_DATA_NOT_FOUND)
    (asserts! (<= cloud-cover u100) ERR_INVALID_DATA)
    (asserts! (<= irradiance u2000) ERR_INVALID_DATA) ;; Max reasonable solar irradiance
    
    (map-set solar-irradiance-data
      { station-id: station-id, timestamp: timestamp }
      {
        irradiance: irradiance,
        temperature: temperature,
        cloud-cover: cloud-cover,
        recorded-at-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (update-wind-data (station-id (string-ascii 32)) (timestamp uint) (wind-speed uint) (wind-direction uint) (gust-speed uint))
  (begin
    (asserts! (is-authorized-operator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? weather-stations { station-id: station-id })) ERR_DATA_NOT_FOUND)
    (asserts! (<= wind-direction u360) ERR_INVALID_DATA)
    (asserts! (<= wind-speed u10000) ERR_INVALID_DATA) ;; Max reasonable wind speed
    
    (map-set wind-speed-data
      { station-id: station-id, timestamp: timestamp }
      {
        wind-speed: wind-speed,
        wind-direction: wind-direction,
        gust-speed: gust-speed,
        recorded-at-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (generate-energy-prediction (station-id (string-ascii 32)) (prediction-date uint))
  (let (
    (solar-data (map-get? solar-irradiance-data { station-id: station-id, timestamp: prediction-date }))
    (wind-data (map-get? wind-speed-data { station-id: station-id, timestamp: prediction-date }))
  )
    (asserts! (is-authorized-operator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? weather-stations { station-id: station-id })) ERR_DATA_NOT_FOUND)
    
    (match solar-data
      solar-info
      (match wind-data
        wind-info
        (let (
          (solar-prediction (calculate-solar-prediction 
            (get irradiance solar-info)
            (get temperature solar-info)
            (get cloud-cover solar-info)))
          (wind-prediction (calculate-wind-prediction (get wind-speed wind-info)))
          (confidence (if (and 
            (is-data-fresh (get recorded-at-block solar-info))
            (is-data-fresh (get recorded-at-block wind-info)))
            u90
            u60))
        )
          (map-set energy-predictions
            { station-id: station-id, prediction-date: prediction-date }
            {
              predicted-solar-output: solar-prediction,
              predicted-wind-output: wind-prediction,
              confidence-level: confidence,
              created-at-block: stacks-block-height
            }
          )
          (ok { 
            solar-output: solar-prediction,
            wind-output: wind-prediction,
            confidence: confidence
          })
        )
        ERR_DATA_NOT_FOUND
      )
      ERR_DATA_NOT_FOUND
    )
  )
)

(define-public (add-oracle-operator (operator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (< (len (var-get oracle-operators)) u10) ERR_INVALID_DATA)
    
    (var-set oracle-operators 
      (unwrap! (as-max-len? 
        (append (var-get oracle-operators) operator) u10) 
        ERR_INVALID_DATA))
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-weather-station (station-id (string-ascii 32)))
  (map-get? weather-stations { station-id: station-id })
)

(define-read-only (get-solar-data (station-id (string-ascii 32)) (timestamp uint))
  (map-get? solar-irradiance-data { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-wind-data (station-id (string-ascii 32)) (timestamp uint))
  (map-get? wind-speed-data { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-energy-prediction (station-id (string-ascii 32)) (prediction-date uint))
  (map-get? energy-predictions { station-id: station-id, prediction-date: prediction-date })
)

(define-read-only (get-total-stations)
  (var-get total-stations)
)

(define-read-only (get-oracle-operators)
  (var-get oracle-operators)
)

(define-read-only (is-data-stale (station-id (string-ascii 32)) (timestamp uint) (data-type (string-ascii 16)))
  (if (is-eq data-type "solar")
    (match (map-get? solar-irradiance-data { station-id: station-id, timestamp: timestamp })
      data (not (is-data-fresh (get recorded-at-block data)))
      true)
    (if (is-eq data-type "wind")
      (match (map-get? wind-speed-data { station-id: station-id, timestamp: timestamp })
        data (not (is-data-fresh (get recorded-at-block data)))
        true)
      true))
)

