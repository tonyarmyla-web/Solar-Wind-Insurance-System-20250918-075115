;; Energy Output Monitoring Contract
;; Integration with solar/wind farm monitoring systems for performance tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1001))
(define-constant ERR_FACILITY_NOT_FOUND (err u1002))
(define-constant ERR_INVALID_DATA (err u1003))
(define-constant ERR_ALREADY_EXISTS (err u1004))
(define-constant MIN_OUTPUT u0)
(define-constant MAX_OUTPUT u1000000) ;; 1 million kWh max
(define-constant BASELINE_PERIOD u30) ;; 30 days for baseline calculation

;; Data Variables
(define-data-var total-facilities uint u0)
(define-data-var contract-active bool true)
(define-data-var monitoring-fee uint u100) ;; 100 STX tokens

;; Data Maps
(define-map energy-facilities
    principal
    {
        facility-id: uint,
        owner: principal,
        facility-type: (string-ascii 20), ;; "solar" or "wind"
        capacity: uint, ;; in kW
        baseline-output: uint, ;; average kWh per day
        location: (string-ascii 100),
        registration-block: uint,
        active: bool
    }
)

(define-map daily-output
    {facility-owner: principal, date: uint}
    {
        actual-output: uint, ;; kWh produced
        expected-output: uint, ;; based on baseline
        performance-ratio: uint, ;; percentage * 100
        weather-conditions: (string-ascii 50),
        recorded-block: uint,
        verified: bool
    }
)

(define-map baseline-calculations
    principal
    {
        total-days: uint,
        total-output: uint,
        average-daily: uint,
        last-calculated: uint,
        samples-count: uint
    }
)

(define-map facility-thresholds
    principal
    {
        min-performance: uint, ;; minimum acceptable performance %
        alert-threshold: uint, ;; threshold for alerts %
        critical-threshold: uint, ;; critical performance %
        consecutive-days: uint ;; days below threshold to trigger
    }
)

;; Public Functions

;; Register a new energy facility
(define-public (register-facility 
    (facility-type (string-ascii 20))
    (capacity uint)
    (location (string-ascii 100))
    (min-performance uint))
    (let (
        (facility-id (+ (var-get total-facilities) u1))
        (current-block burn-block-height)
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? energy-facilities tx-sender)) ERR_ALREADY_EXISTS)
        (asserts! (> capacity u0) ERR_INVALID_DATA)
        (asserts! (and (>= min-performance u50) (<= min-performance u100)) ERR_INVALID_DATA)
        (asserts! (or (is-eq facility-type "solar") (is-eq facility-type "wind")) ERR_INVALID_DATA)
        
        (map-set energy-facilities tx-sender {
            facility-id: facility-id,
            owner: tx-sender,
            facility-type: facility-type,
            capacity: capacity,
            baseline-output: u0,
            location: location,
            registration-block: current-block,
            active: true
        })
        
        (map-set facility-thresholds tx-sender {
            min-performance: min-performance,
            alert-threshold: (- min-performance u10),
            critical-threshold: (- min-performance u20),
            consecutive-days: u3
        })
        
        (var-set total-facilities facility-id)
        (ok facility-id)
    )
)

;; Record daily energy output
(define-public (record-daily-output
    (date uint)
    (actual-output uint)
    (expected-output uint)
    (weather-conditions (string-ascii 50)))
    (let (
        (facility-data (unwrap! (map-get? energy-facilities tx-sender) ERR_FACILITY_NOT_FOUND))
        (performance-ratio (if (> expected-output u0) 
                            (/ (* actual-output u10000) expected-output)
                            u10000))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (get active facility-data) ERR_UNAUTHORIZED)
        (asserts! (<= actual-output MAX_OUTPUT) ERR_INVALID_DATA)
        (asserts! (<= expected-output MAX_OUTPUT) ERR_INVALID_DATA)
        
        (map-set daily-output {facility-owner: tx-sender, date: date} {
            actual-output: actual-output,
            expected-output: expected-output,
            performance-ratio: performance-ratio,
            weather-conditions: weather-conditions,
            recorded-block: burn-block-height,
            verified: false
        })
        
        ;; Update baseline calculation
        (update-baseline-calculation actual-output)
        
        (ok performance-ratio)
    )
)

;; Verify recorded output (admin function)
(define-public (verify-output (facility-owner principal) (date uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        
        (match (map-get? daily-output {facility-owner: facility-owner, date: date})
            output-data (begin
                (map-set daily-output {facility-owner: facility-owner, date: date}
                    (merge output-data {verified: true}))
                (ok true)
            )
            ERR_INVALID_DATA
        )
    )
)

;; Update facility baseline
(define-public (update-facility-baseline (new-baseline uint))
    (let (
        (facility-data (unwrap! (map-get? energy-facilities tx-sender) ERR_FACILITY_NOT_FOUND))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (get active facility-data) ERR_UNAUTHORIZED)
        (asserts! (> new-baseline u0) ERR_INVALID_DATA)
        
        (map-set energy-facilities tx-sender
            (merge facility-data {baseline-output: new-baseline}))
        
        (ok new-baseline)
    )
)

;; Set facility alert thresholds
(define-public (set-thresholds
    (min-performance uint)
    (alert-threshold uint)
    (critical-threshold uint)
    (consecutive-days uint))
    (begin
        (asserts! (is-some (map-get? energy-facilities tx-sender)) ERR_FACILITY_NOT_FOUND)
        (asserts! (and (>= min-performance u50) (<= min-performance u100)) ERR_INVALID_DATA)
        (asserts! (< alert-threshold min-performance) ERR_INVALID_DATA)
        (asserts! (< critical-threshold alert-threshold) ERR_INVALID_DATA)
        (asserts! (and (>= consecutive-days u1) (<= consecutive-days u30)) ERR_INVALID_DATA)
        
        (map-set facility-thresholds tx-sender {
            min-performance: min-performance,
            alert-threshold: alert-threshold,
            critical-threshold: critical-threshold,
            consecutive-days: consecutive-days
        })
        
        (ok true)
    )
)

;; Deactivate facility
(define-public (deactivate-facility)
    (let (
        (facility-data (unwrap! (map-get? energy-facilities tx-sender) ERR_FACILITY_NOT_FOUND))
    )
        (asserts! (get active facility-data) ERR_UNAUTHORIZED)
        
        (map-set energy-facilities tx-sender
            (merge facility-data {active: false}))
        
        (ok true)
    )
)

;; Read-only Functions

;; Get facility information
(define-read-only (get-facility-info (owner principal))
    (map-get? energy-facilities owner)
)

;; Get daily output data
(define-read-only (get-daily-output (facility-owner principal) (date uint))
    (map-get? daily-output {facility-owner: facility-owner, date: date})
)

;; Get baseline calculation
(define-read-only (get-baseline-data (owner principal))
    (map-get? baseline-calculations owner)
)

;; Get facility thresholds
(define-read-only (get-facility-thresholds (owner principal))
    (map-get? facility-thresholds owner)
)

;; Get total registered facilities
(define-read-only (get-total-facilities)
    (var-get total-facilities)
)

;; Check if facility meets performance threshold
(define-read-only (check-performance-status (owner principal) (current-ratio uint))
    (match (map-get? facility-thresholds owner)
        thresholds (let (
            (min-perf (get min-performance thresholds))
            (alert-perf (get alert-threshold thresholds))
            (critical-perf (get critical-threshold thresholds))
        )
            (if (>= current-ratio min-perf)
                "normal"
                (if (>= current-ratio alert-perf)
                    "alert"
                    (if (>= current-ratio critical-perf)
                        "warning"
                        "critical"))
            )
        )
        "not-found"
    )
)

;; Calculate performance trend (last 7 days)
(define-read-only (get-performance-trend (owner principal) (end-date uint))
    (let (
        (day1 (get-daily-performance owner end-date))
        (day2 (get-daily-performance owner (- end-date u1)))
        (day3 (get-daily-performance owner (- end-date u2)))
        (day4 (get-daily-performance owner (- end-date u3)))
        (day5 (get-daily-performance owner (- end-date u4)))
        (day6 (get-daily-performance owner (- end-date u5)))
        (day7 (get-daily-performance owner (- end-date u6)))
    )
        {
            recent-days: (list day1 day2 day3 day4 day5 day6 day7),
            average: (/ (+ day1 day2 day3 day4 day5 day6 day7) u7),
            trend: (if (> day1 day7) "improving" "declining")
        }
    )
)

;; Private Functions

;; Update baseline calculation with new data point
(define-private (update-baseline-calculation (new-output uint))
    (match (map-get? baseline-calculations tx-sender)
        baseline-data (let (
            (new-total (+ (get total-output baseline-data) new-output))
            (new-count (+ (get samples-count baseline-data) u1))
            (new-average (/ new-total new-count))
        )
            (map-set baseline-calculations tx-sender {
                total-days: (get total-days baseline-data),
                total-output: new-total,
                average-daily: new-average,
                last-calculated: burn-block-height,
                samples-count: new-count
            })
        )
        ;; First entry
        (map-set baseline-calculations tx-sender {
            total-days: u1,
            total-output: new-output,
            average-daily: new-output,
            last-calculated: burn-block-height,
            samples-count: u1
        })
    )
)

;; Get daily performance ratio
(define-private (get-daily-performance (owner principal) (date uint))
    (match (map-get? daily-output {facility-owner: owner, date: date})
        output-data (get performance-ratio output-data)
        u0
    )
)

;; Contract initialization
(begin
    (print {event: "contract-initialized", owner: CONTRACT_OWNER})
)

