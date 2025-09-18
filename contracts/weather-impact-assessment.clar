;; Weather Impact Assessment Contract
;; Correlation of weather data with energy output for underperformance detection

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u2001))
(define-constant ERR_INVALID_DATA (err u2002))
(define-constant ERR_WEATHER_NOT_FOUND (err u2003))
(define-constant ERR_ASSESSMENT_EXISTS (err u2004))
(define-constant MAX_WIND_SPEED u200) ;; 200 km/h max wind speed
(define-constant MAX_SOLAR_IRRADIANCE u2000) ;; 2000 W/m2 max solar irradiance
(define-constant MIN_TEMPERATURE -5000) ;; -50C minimum temperature (scaled by 100)
(define-constant MAX_TEMPERATURE u60) ;; 60C maximum temperature

;; Data Variables
(define-data-var total-assessments uint u0)
(define-data-var contract-active bool true)
(define-data-var weather-oracle-fee uint u50) ;; 50 STX for weather data
(define-data-var assessment-threshold uint u80) ;; 80% minimum performance threshold

;; Data Maps
(define-map weather-stations
    uint ;; station-id
    {
        location: (string-ascii 100),
        operator: principal,
        station-type: (string-ascii 20), ;; "solar" or "wind" or "combined"
        active: bool,
        last-update: uint,
        registration-block: uint
    }
)

(define-map weather-data
    {station-id: uint, date: uint}
    {
        temperature: int, ;; in Celsius * 100 (for precision)
        humidity: uint, ;; percentage * 100
        wind-speed: uint, ;; km/h * 100
        solar-irradiance: uint, ;; W/m2 * 100
        precipitation: uint, ;; mm * 100
        cloud-cover: uint, ;; percentage * 100
        recorded-block: uint,
        data-source: (string-ascii 50),
        verified: bool
    }
)

(define-map impact-assessments
    {facility-owner: principal, date: uint}
    {
        assessment-id: uint,
        station-id: uint,
        expected-performance: uint, ;; based on weather conditions
        actual-performance: uint, ;; from energy monitoring
        weather-impact-score: uint, ;; 0-10000 (0-100%)
        underperformance-cause: (string-ascii 100),
        assessment-block: uint,
        assessor: principal,
        verified: bool
    }
)

(define-map weather-performance-correlation
    {station-id: uint, weather-type: (string-ascii 20)}
    {
        correlation-coefficient: int, ;; -10000 to 10000 (-1.0 to 1.0)
        sample-count: uint,
        last-updated: uint,
        confidence-level: uint ;; percentage * 100
    }
)

(define-map facility-weather-mapping
    principal ;; facility owner
    {
        primary-station: uint,
        backup-stations: (list 3 uint),
        weather-weight-solar: uint, ;; weight for solar conditions
        weather-weight-wind: uint, ;; weight for wind conditions
        location-factor: uint ;; geographic adjustment factor
    }
)

;; Public Functions

;; Register a weather monitoring station
(define-public (register-weather-station
    (station-id uint)
    (location (string-ascii 100))
    (station-type (string-ascii 20)))
    (begin
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? weather-stations station-id)) ERR_ASSESSMENT_EXISTS)
        (asserts! (or (is-eq station-type "solar") 
                     (or (is-eq station-type "wind") (is-eq station-type "combined"))) ERR_INVALID_DATA)
        
        (map-set weather-stations station-id {
            location: location,
            operator: tx-sender,
            station-type: station-type,
            active: true,
            last-update: burn-block-height,
            registration-block: burn-block-height
        })
        
        (ok station-id)
    )
)

;; Record weather data for a station
(define-public (record-weather-data
    (station-id uint)
    (date uint)
    (temperature int)
    (humidity uint)
    (wind-speed uint)
    (solar-irradiance uint)
    (precipitation uint)
    (cloud-cover uint)
    (data-source (string-ascii 50)))
    (let (
        (station-data (unwrap! (map-get? weather-stations station-id) ERR_WEATHER_NOT_FOUND))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (or (is-eq tx-sender (get operator station-data)) 
                     (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
        (asserts! (get active station-data) ERR_UNAUTHORIZED)
        (asserts! (and (>= temperature MIN_TEMPERATURE) (<= temperature MAX_TEMPERATURE)) ERR_INVALID_DATA)
        (asserts! (<= humidity u10000) ERR_INVALID_DATA) ;; 100% max
        (asserts! (<= wind-speed MAX_WIND_SPEED) ERR_INVALID_DATA)
        (asserts! (<= solar-irradiance MAX_SOLAR_IRRADIANCE) ERR_INVALID_DATA)
        (asserts! (<= cloud-cover u10000) ERR_INVALID_DATA) ;; 100% max
        
        (map-set weather-data {station-id: station-id, date: date} {
            temperature: temperature,
            humidity: humidity,
            wind-speed: wind-speed,
            solar-irradiance: solar-irradiance,
            precipitation: precipitation,
            cloud-cover: cloud-cover,
            recorded-block: burn-block-height,
            data-source: data-source,
            verified: false
        })
        
        ;; Update station's last update time
        (map-set weather-stations station-id
            (merge station-data {last-update: burn-block-height}))
        
        (ok true)
    )
)

;; Create weather impact assessment
(define-public (create-impact-assessment
    (facility-owner principal)
    (date uint)
    (station-id uint)
    (actual-performance uint)
    (underperformance-cause (string-ascii 100)))
    (let (
        (assessment-id (+ (var-get total-assessments) u1))
        (weather-info (unwrap! (map-get? weather-data {station-id: station-id, date: date}) ERR_WEATHER_NOT_FOUND))
        (station-info (unwrap! (map-get? weather-stations station-id) ERR_WEATHER_NOT_FOUND))
        (expected-perf (calculate-expected-performance station-id weather-info))
        (impact-score (calculate-weather-impact weather-info expected-perf actual-performance))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (get verified weather-info) ERR_INVALID_DATA)
        (asserts! (<= actual-performance u10000) ERR_INVALID_DATA) ;; 100% max
        
        (map-set impact-assessments {facility-owner: facility-owner, date: date} {
            assessment-id: assessment-id,
            station-id: station-id,
            expected-performance: expected-perf,
            actual-performance: actual-performance,
            weather-impact-score: impact-score,
            underperformance-cause: underperformance-cause,
            assessment-block: burn-block-height,
            assessor: tx-sender,
            verified: false
        })
        
        (var-set total-assessments assessment-id)
        (ok assessment-id)
    )
)

;; Verify weather impact assessment
(define-public (verify-assessment (facility-owner principal) (date uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        
        (match (map-get? impact-assessments {facility-owner: facility-owner, date: date})
            assessment-data (begin
                (map-set impact-assessments {facility-owner: facility-owner, date: date}
                    (merge assessment-data {verified: true}))
                (ok true)
            )
            ERR_INVALID_DATA
        )
    )
)

;; Link facility to weather station
(define-public (link-facility-to-station
    (primary-station uint)
    (backup-stations (list 3 uint))
    (solar-weight uint)
    (wind-weight uint)
    (location-factor uint))
    (begin
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? weather-stations primary-station)) ERR_WEATHER_NOT_FOUND)
        (asserts! (and (<= solar-weight u10000) (<= wind-weight u10000)) ERR_INVALID_DATA)
        (asserts! (and (>= location-factor u5000) (<= location-factor u15000)) ERR_INVALID_DATA) ;; 50-150%
        
        (map-set facility-weather-mapping tx-sender {
            primary-station: primary-station,
            backup-stations: backup-stations,
            weather-weight-solar: solar-weight,
            weather-weight-wind: wind-weight,
            location-factor: location-factor
        })
        
        (ok true)
    )
)

;; Update weather-performance correlation
(define-public (update-correlation
    (station-id uint)
    (weather-type (string-ascii 20))
    (correlation-coefficient int)
    (confidence-level uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (and (>= correlation-coefficient -10000) (<= correlation-coefficient 10000)) ERR_INVALID_DATA)
        (asserts! (<= confidence-level u10000) ERR_INVALID_DATA)
        
        (map-set weather-performance-correlation {station-id: station-id, weather-type: weather-type} {
            correlation-coefficient: correlation-coefficient,
            sample-count: (+ (get-correlation-samples station-id weather-type) u1),
            last-updated: burn-block-height,
            confidence-level: confidence-level
        })
        
        (ok true)
    )
)

;; Read-only Functions

;; Get weather station information
(define-read-only (get-weather-station (station-id uint))
    (map-get? weather-stations station-id)
)

;; Get weather data for specific date
(define-read-only (get-weather-data (station-id uint) (date uint))
    (map-get? weather-data {station-id: station-id, date: date})
)

;; Get impact assessment
(define-read-only (get-impact-assessment (facility-owner principal) (date uint))
    (map-get? impact-assessments {facility-owner: facility-owner, date: date})
)

;; Get facility weather mapping
(define-read-only (get-facility-mapping (facility-owner principal))
    (map-get? facility-weather-mapping facility-owner)
)

;; Get weather correlation data
(define-read-only (get-weather-correlation (station-id uint) (weather-type (string-ascii 20)))
    (map-get? weather-performance-correlation {station-id: station-id, weather-type: weather-type})
)

;; Check if weather conditions justify underperformance
(define-read-only (assess-weather-justification (station-id uint) (date uint) (performance-drop uint))
    (match (map-get? weather-data {station-id: station-id, date: date})
        weather-info (let (
            (solar-impact (assess-solar-impact weather-info))
            (wind-impact (assess-wind-impact weather-info))
            (temperature-impact (assess-temperature-impact weather-info))
            (combined-impact (+ (+ solar-impact wind-impact) temperature-impact))
        )
            {
                justified: (>= combined-impact performance-drop),
                solar-impact: solar-impact,
                wind-impact: wind-impact,
                temperature-impact: temperature-impact,
                total-impact: combined-impact
            }
        )
        {justified: false, solar-impact: u0, wind-impact: u0, temperature-impact: u0, total-impact: u0}
    )
)

;; Get weather severity score for a date
(define-read-only (get-weather-severity (station-id uint) (date uint))
    (match (map-get? weather-data {station-id: station-id, date: date})
        weather-info (calculate-weather-severity weather-info)
        u0
    )
)

;; Private Functions

;; Calculate expected performance based on weather conditions
(define-private (calculate-expected-performance (station-id uint) (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool))))
    (let (
        (solar-factor (solar-performance-factor (get solar-irradiance weather-info) (get cloud-cover weather-info)))
        (wind-factor (wind-performance-factor (get wind-speed weather-info)))
        (temp-factor (temperature-performance-factor (get temperature weather-info)))
        (humidity-factor (humidity-performance-factor (get humidity weather-info)))
    )
        ;; Combine factors with weights (simplified calculation)
        (/ (+ (+ (* solar-factor u25) (* wind-factor u25)) 
              (+ (* temp-factor u25) (* humidity-factor u25))) u100)
    )
)

;; Calculate weather impact score
(define-private (calculate-weather-impact 
    (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool)))
    (expected-performance uint)
    (actual-performance uint))
    (let (
        (performance-diff (if (> expected-performance actual-performance)
                            (- expected-performance actual-performance)
                            u0))
        (weather-severity (calculate-weather-severity weather-info))
    )
        ;; Impact score based on performance difference and weather severity
        (if (> expected-performance u0)
            (/ (* performance-diff weather-severity) expected-performance)
            u0)
    )
)

;; Calculate overall weather severity
(define-private (calculate-weather-severity (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool))))
    (let (
        (temp-severity (if (or (< (get temperature weather-info) 0) (> (get temperature weather-info) 3500)) u2000 u0))
        (wind-severity (if (> (get wind-speed weather-info) u5000) u1500 u0)) ;; > 50 km/h
        (cloud-severity (if (> (get cloud-cover weather-info) u8000) u1000 u0)) ;; > 80% cloud cover
        (rain-severity (if (> (get precipitation weather-info) u1000) u500 u0)) ;; > 10mm rain
    )
        (+ (+ temp-severity wind-severity) (+ cloud-severity rain-severity))
    )
)

;; Solar performance factor calculation
(define-private (solar-performance-factor (irradiance uint) (cloud-cover uint))
    (let (
        (base-factor (/ (* irradiance u100) u200000)) ;; normalize to 2000 W/m2
        (cloud-reduction (/ (* cloud-cover u30) u10000)) ;; 30% max reduction from clouds
    )
        (if (> base-factor cloud-reduction)
            (- base-factor cloud-reduction)
            u0)
    )
)

;; Wind performance factor calculation
(define-private (wind-performance-factor (wind-speed uint))
    (if (< wind-speed u300) ;; < 3 m/s (cut-in speed)
        u0
        (if (< wind-speed u1500) ;; < 15 m/s (optimal range)
            (/ (* wind-speed u100) u1500)
            (if (< wind-speed u2500) ;; < 25 m/s (cut-out speed)
                u10000 ;; 100% performance
                u0 ;; shut down for safety
            )
        )
    )
)

;; Temperature performance factor
(define-private (temperature-performance-factor (temperature int))
    (if (and (>= temperature 500) (<= temperature 2500)) ;; 5C to 25C optimal
        u10000 ;; 100% performance
        (if (or (< temperature 0) (> temperature 4000)) ;; < 0C or > 40C
            u7000 ;; 70% performance
            u8500 ;; 85% performance
        )
    )
)

;; Humidity performance factor
(define-private (humidity-performance-factor (humidity uint))
    (if (> humidity u9000) ;; > 90% humidity
        u9000 ;; 90% performance due to potential issues
        u10000 ;; 100% performance
    )
)

;; Assess solar impact
(define-private (assess-solar-impact (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool))))
    (let (
        (irradiance (get solar-irradiance weather-info))
        (clouds (get cloud-cover weather-info))
    )
        (if (< irradiance u50000) ;; < 500 W/m2
            (if (> clouds u7000) u3000 u2000) ;; 30% or 20% impact
            (if (> clouds u8000) u1000 u0) ;; 10% or no impact
        )
    )
)

;; Assess wind impact
(define-private (assess-wind-impact (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool))))
    (let (
        (wind (get wind-speed weather-info))
    )
        (if (< wind u300) ;; < 3 m/s
            u4000 ;; 40% impact (no wind)
            (if (> wind u2500) ;; > 25 m/s
                u5000 ;; 50% impact (too windy, safety shutdown)
                u0 ;; no impact
            )
        )
    )
)

;; Assess temperature impact
(define-private (assess-temperature-impact (weather-info (tuple (temperature int) (humidity uint) (wind-speed uint) (solar-irradiance uint) (precipitation uint) (cloud-cover uint) (recorded-block uint) (data-source (string-ascii 50)) (verified bool))))
    (let (
        (temp (get temperature weather-info))
    )
        (if (< temp 0) ;; < 0C
            u2000 ;; 20% impact (freezing conditions)
            (if (> temp 4000) ;; > 40C
                u1500 ;; 15% impact (overheating)
                u0 ;; no impact
            )
        )
    )
)

;; Get correlation sample count
(define-private (get-correlation-samples (station-id uint) (weather-type (string-ascii 20)))
    (match (map-get? weather-performance-correlation {station-id: station-id, weather-type: weather-type})
        correlation-data (get sample-count correlation-data)
        u0
    )
)

;; Contract initialization
(begin
    (print {event: "weather-assessment-initialized", owner: CONTRACT_OWNER})
)

