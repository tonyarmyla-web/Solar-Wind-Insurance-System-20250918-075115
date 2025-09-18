;; Production Loss Claims Contract
;; Automated compensation for weather-related production losses below thresholds

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u3001))
(define-constant ERR_CLAIM_NOT_FOUND (err u3002))
(define-constant ERR_INVALID_DATA (err u3003))
(define-constant ERR_INSUFFICIENT_FUNDS (err u3004))
(define-constant ERR_CLAIM_ALREADY_EXISTS (err u3005))
(define-constant ERR_CLAIM_EXPIRED (err u3006))
(define-constant ERR_POLICY_NOT_ACTIVE (err u3007))
(define-constant MIN_CLAIM_AMOUNT u1000000) ;; 1 STX minimum
(define-constant MAX_CLAIM_AMOUNT u100000000000) ;; 1000 STX maximum
(define-constant CLAIM_PROCESSING_FEE u500000) ;; 0.5 STX processing fee
(define-constant BLOCKS_PER_DAY u144) ;; approximate blocks per day
(define-constant MAX_CLAIM_PERIOD u30) ;; 30 days max to file claim

;; Data Variables
(define-data-var total-claims uint u0)
(define-data-var total-policies uint u0)
(define-data-var contract-active bool true)
(define-data-var contract-balance uint u0)
(define-data-var total-payouts uint u0)
(define-data-var claims-processed uint u0)

;; Data Maps
(define-map insurance-policies
    principal ;; policy holder
    {
        policy-id: uint,
        facility-type: (string-ascii 20), ;; "solar" or "wind"
        coverage-amount: uint, ;; maximum coverage in STX
        premium-paid: uint, ;; premium amount paid
        policy-start: uint, ;; block height when policy starts
        policy-duration: uint, ;; duration in blocks
        deductible: uint, ;; deductible amount
        min-performance-threshold: uint, ;; minimum performance % to trigger claim
        active: bool,
        claims-count: uint
    }
)

(define-map loss-claims
    {policy-holder: principal, claim-date: uint}
    {
        claim-id: uint,
        loss-amount: uint, ;; estimated loss in STX
        production-shortfall: uint, ;; percentage below threshold
        weather-verified: bool, ;; weather impact verified
        supporting-evidence: (string-ascii 200),
        claim-status: (string-ascii 20), ;; "pending", "approved", "denied", "paid"
        filed-block: uint,
        processed-block: uint,
        payout-amount: uint,
        assessor: (optional principal)
    }
)

(define-map claim-assessments
    uint ;; claim-id
    {
        weather-impact-score: uint, ;; from weather assessment contract
        energy-performance-data: uint, ;; from energy monitoring
        baseline-comparison: uint, ;; comparison with baseline
        assessment-result: (string-ascii 50),
        recommended-payout: uint,
        assessor-notes: (string-ascii 300),
        assessment-block: uint
    }
)

(define-map premium-calculations
    principal
    {
        base-premium: uint,
        risk-multiplier: uint, ;; based on location and facility type
        coverage-factor: uint, ;; based on coverage amount
        historical-performance: uint, ;; based on past claims
        final-premium: uint,
        last-calculated: uint
    }
)

(define-map payout-history
    uint ;; payout-id
    {
        policy-holder: principal,
        claim-id: uint,
        payout-amount: uint,
        payout-date: uint,
        payout-block: uint,
        transaction-id: (optional (buff 32))
    }
)

;; Public Functions

;; Purchase insurance policy
(define-public (purchase-policy
    (facility-type (string-ascii 20))
    (coverage-amount uint)
    (policy-duration uint)
    (deductible uint)
    (min-threshold uint))
    (let (
        (policy-id (+ (var-get total-policies) u1))
        (premium-cost (calculate-premium coverage-amount facility-type min-threshold))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? insurance-policies tx-sender)) ERR_CLAIM_ALREADY_EXISTS)
        (asserts! (and (>= coverage-amount u10000000) (<= coverage-amount u100000000000)) ERR_INVALID_DATA) ;; 10-1000 STX
        (asserts! (and (>= policy-duration u4320) (<= policy-duration u52560)) ERR_INVALID_DATA) ;; 30-365 days
        (asserts! (<= deductible (/ coverage-amount u10)) ERR_INVALID_DATA) ;; max 10% deductible
        (asserts! (and (>= min-threshold u50) (<= min-threshold u95)) ERR_INVALID_DATA) ;; 50-95%
        (asserts! (or (is-eq facility-type "solar") (is-eq facility-type "wind")) ERR_INVALID_DATA)
        
        ;; Transfer premium payment
        (try! (stx-transfer? premium-cost tx-sender (as-contract tx-sender)))
        
        (map-set insurance-policies tx-sender {
            policy-id: policy-id,
            facility-type: facility-type,
            coverage-amount: coverage-amount,
            premium-paid: premium-cost,
            policy-start: burn-burn-block-height,
            policy-duration: policy-duration,
            deductible: deductible,
            min-performance-threshold: min-threshold,
            active: true,
            claims-count: u0
        })
        
        (var-set total-policies policy-id)
        (var-set contract-balance (+ (var-get contract-balance) premium-cost))
        
        (ok policy-id)
    )
)

;; File a production loss claim
(define-public (file-claim
    (claim-date uint)
    (loss-amount uint)
    (production-shortfall uint)
    (supporting-evidence (string-ascii 200)))
    (let (
        (policy-data (unwrap! (map-get? insurance-policies tx-sender) ERR_POLICY_NOT_ACTIVE))
        (claim-id (+ (var-get total-claims) u1))
        (policy-end (+ (get policy-start policy-data) (get policy-duration policy-data)))
    )
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (get active policy-data) ERR_POLICY_NOT_ACTIVE)
        (asserts! (< burn-block-height policy-end) ERR_CLAIM_EXPIRED)
        (asserts! (< production-shortfall (get min-performance-threshold policy-data)) ERR_INVALID_DATA)
        (asserts! (and (>= loss-amount MIN_CLAIM_AMOUNT) (<= loss-amount (get coverage-amount policy-data))) ERR_INVALID_DATA)
        (asserts! (<= claim-date burn-block-height) ERR_INVALID_DATA)
        (asserts! (> claim-date (- burn-block-height (* BLOCKS_PER_DAY MAX_CLAIM_PERIOD))) ERR_CLAIM_EXPIRED)
        
        ;; Check if claim already exists for this date
        (asserts! (is-none (map-get? loss-claims {policy-holder: tx-sender, claim-date: claim-date})) ERR_CLAIM_ALREADY_EXISTS)
        
        ;; Pay processing fee
        (try! (stx-transfer? CLAIM_PROCESSING_FEE tx-sender (as-contract tx-sender)))
        
        (map-set loss-claims {policy-holder: tx-sender, claim-date: claim-date} {
            claim-id: claim-id,
            loss-amount: loss-amount,
            production-shortfall: production-shortfall,
            weather-verified: false,
            supporting-evidence: supporting-evidence,
            claim-status: "pending",
            filed-block: burn-block-height,
            processed-block: u0,
            payout-amount: u0,
            assessor: none
        })
        
        ;; Update policy claims count
        (map-set insurance-policies tx-sender
            (merge policy-data {claims-count: (+ (get claims-count policy-data) u1)}))
        
        (var-set total-claims claim-id)
        (var-set contract-balance (+ (var-get contract-balance) CLAIM_PROCESSING_FEE))
        
        (ok claim-id)
    )
)

;; Process claim assessment
(define-public (process-claim
    (policy-holder principal)
    (claim-date uint)
    (weather-impact-score uint)
    (energy-performance-data uint)
    (assessment-result (string-ascii 50))
    (assessor-notes (string-ascii 300)))
    (let (
        (claim-data (unwrap! (map-get? loss-claims {policy-holder: policy-holder, claim-date: claim-date}) ERR_CLAIM_NOT_FOUND))
        (policy-data (unwrap! (map-get? insurance-policies policy-holder) ERR_POLICY_NOT_ACTIVE))
        (claim-id (get claim-id claim-data))
        (recommended-payout (calculate-payout claim-data policy-data weather-impact-score))
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                     (is-eq tx-sender policy-holder)) ERR_UNAUTHORIZED)
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get claim-status claim-data) "pending") ERR_INVALID_DATA)
        (asserts! (<= weather-impact-score u10000) ERR_INVALID_DATA)
        
        (map-set claim-assessments claim-id {
            weather-impact-score: weather-impact-score,
            energy-performance-data: energy-performance-data,
            baseline-comparison: (get production-shortfall claim-data),
            assessment-result: assessment-result,
            recommended-payout: recommended-payout,
            assessor-notes: assessor-notes,
            assessment-block: burn-block-height
        })
        
        ;; Update claim status
        (map-set loss-claims {policy-holder: policy-holder, claim-date: claim-date}
            (merge claim-data {
                weather-verified: (> weather-impact-score u2000), ;; 20% threshold
                processed-block: burn-block-height,
                assessor: (some tx-sender),
                claim-status: (if (> recommended-payout u0) "approved" "denied")
            }))
        
        (ok recommended-payout)
    )
)

;; Execute approved claim payout
(define-public (execute-payout (policy-holder principal) (claim-date uint))
    (let (
        (claim-data (unwrap! (map-get? loss-claims {policy-holder: policy-holder, claim-date: claim-date}) ERR_CLAIM_NOT_FOUND))
        (claim-id (get claim-id claim-data))
        (assessment-data (unwrap! (map-get? claim-assessments claim-id) ERR_CLAIM_NOT_FOUND))
        (payout-amount (get recommended-payout assessment-data))
        (payout-id (+ (var-get claims-processed) u1))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get claim-status claim-data) "approved") ERR_INVALID_DATA)
        (asserts! (> payout-amount u0) ERR_INVALID_DATA)
        (asserts! (>= (var-get contract-balance) payout-amount) ERR_INSUFFICIENT_FUNDS)
        
        ;; Execute payout
        (try! (as-contract (stx-transfer? payout-amount tx-sender policy-holder)))
        
        ;; Update claim status
        (map-set loss-claims {policy-holder: policy-holder, claim-date: claim-date}
            (merge claim-data {
                claim-status: "paid",
                payout-amount: payout-amount
            }))
        
        ;; Record payout history
        (map-set payout-history payout-id {
            policy-holder: policy-holder,
            claim-id: claim-id,
            payout-amount: payout-amount,
            payout-date: claim-date,
            payout-block: burn-block-height,
            transaction-id: none
        })
        
        ;; Update contract state
        (var-set contract-balance (- (var-get contract-balance) payout-amount))
        (var-set total-payouts (+ (var-get total-payouts) payout-amount))
        (var-set claims-processed payout-id)
        
        (ok payout-amount)
    )
)

;; Cancel policy
(define-public (cancel-policy)
    (let (
        (policy-data (unwrap! (map-get? insurance-policies tx-sender) ERR_POLICY_NOT_ACTIVE))
        (refund-amount (calculate-refund policy-data))
    )
        (asserts! (get active policy-data) ERR_POLICY_NOT_ACTIVE)
        (asserts! (is-eq (get claims-count policy-data) u0) ERR_INVALID_DATA) ;; No claims filed
        
        ;; Update policy status
        (map-set insurance-policies tx-sender
            (merge policy-data {active: false}))
        
        ;; Process refund if applicable
        (if (> refund-amount u0)
            (begin
                (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
                (var-set contract-balance (- (var-get contract-balance) refund-amount))
            )
            true
        )
        
        (ok refund-amount)
    )
)

;; Read-only Functions

;; Get policy information
(define-read-only (get-policy-info (policy-holder principal))
    (map-get? insurance-policies policy-holder)
)

;; Get claim information
(define-read-only (get-claim-info (policy-holder principal) (claim-date uint))
    (map-get? loss-claims {policy-holder: policy-holder, claim-date: claim-date})
)

;; Get claim assessment
(define-read-only (get-claim-assessment (claim-id uint))
    (map-get? claim-assessments claim-id)
)

;; Get payout history
(define-read-only (get-payout-info (payout-id uint))
    (map-get? payout-history payout-id)
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    {
        total-policies: (var-get total-policies),
        total-claims: (var-get total-claims),
        total-payouts: (var-get total-payouts),
        contract-balance: (var-get contract-balance),
        claims-processed: (var-get claims-processed),
        contract-active: (var-get contract-active)
    }
)

;; Check policy eligibility
(define-read-only (check-policy-eligibility (facility-type (string-ascii 20)) (coverage-amount uint))
    (and (var-get contract-active)
         (or (is-eq facility-type "solar") (is-eq facility-type "wind"))
         (and (>= coverage-amount u10000000) (<= coverage-amount u100000000000)))
)

;; Calculate premium estimate
(define-read-only (estimate-premium (coverage-amount uint) (facility-type (string-ascii 20)) (min-threshold uint))
    (calculate-premium coverage-amount facility-type min-threshold)
)

;; Check claim eligibility
(define-read-only (check-claim-eligibility (policy-holder principal) (performance-drop uint))
    (match (map-get? insurance-policies policy-holder)
        policy-data {
            eligible: (and (get active policy-data)
                          (< performance-drop (get min-performance-threshold policy-data))
                          (< burn-block-height (+ (get policy-start policy-data) (get policy-duration policy-data)))),
            min-threshold: (get min-performance-threshold policy-data),
            coverage-amount: (get coverage-amount policy-data),
            deductible: (get deductible policy-data)
        }
        {eligible: false, min-threshold: u0, coverage-amount: u0, deductible: u0}
    )
)

;; Private Functions

;; Calculate insurance premium
(define-private (calculate-premium (coverage-amount uint) (facility-type (string-ascii 20)) (min-threshold uint))
    (let (
        (base-rate (if (is-eq facility-type "solar") u300 u500)) ;; 3% for solar, 5% for wind
        (coverage-factor (/ coverage-amount u1000000)) ;; per STX
        (threshold-adjustment (if (> min-threshold u80) u80 u120)) ;; 20% discount for higher thresholds
        (risk-premium (/ (* coverage-factor base-rate) u100))
    )
        (/ (* risk-premium threshold-adjustment) u100)
    )
)

;; Calculate claim payout amount
(define-private (calculate-payout 
    (claim-data (tuple (claim-id uint) (loss-amount uint) (production-shortfall uint) (weather-verified bool) (supporting-evidence (string-ascii 200)) (claim-status (string-ascii 20)) (filed-block uint) (processed-block uint) (payout-amount uint) (assessor (optional principal))))
    (policy-data (tuple (policy-id uint) (facility-type (string-ascii 20)) (coverage-amount uint) (premium-paid uint) (policy-start uint) (policy-duration uint) (deductible uint) (min-performance-threshold uint) (active bool) (claims-count uint)))
    (weather-impact-score uint))
    (let (
        (loss-amount (get loss-amount claim-data))
        (deductible (get deductible policy-data))
        (max-coverage (get coverage-amount policy-data))
        (weather-verified (get weather-verified claim-data))
        (performance-gap (- (get min-performance-threshold policy-data) (get production-shortfall claim-data)))
    )
        (if (and weather-verified (> weather-impact-score u2000)) ;; 20% minimum weather impact
            (let (
                (gross-payout (if (> loss-amount deductible) (- loss-amount deductible) u0))
                (weather-adjustment (/ (* gross-payout weather-impact-score) u10000))
                (final-payout (if (> weather-adjustment max-coverage) max-coverage weather-adjustment))
            )
                final-payout
            )
            u0 ;; No payout if weather impact insufficient
        )
    )
)

;; Calculate policy refund
(define-private (calculate-refund 
    (policy-data (tuple (policy-id uint) (facility-type (string-ascii 20)) (coverage-amount uint) (premium-paid uint) (policy-start uint) (policy-duration uint) (deductible uint) (min-performance-threshold uint) (active bool) (claims-count uint))))
    (let (
        (elapsed-blocks (- burn-block-height (get policy-start policy-data)))
        (policy-duration (get policy-duration policy-data))
        (premium-paid (get premium-paid policy-data))
    )
        (if (< elapsed-blocks (/ policy-duration u10)) ;; Within 10% of policy period
            (/ (* premium-paid u80) u100) ;; 80% refund
            (if (< elapsed-blocks (/ policy-duration u4)) ;; Within 25% of policy period
                (/ (* premium-paid u50) u100) ;; 50% refund
                u0 ;; No refund after 25%
            )
        )
    )
)

;; Contract initialization with fund seeding
(define-public (initialize-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set contract-active true)
        (print {event: "claims-contract-initialized", owner: CONTRACT_OWNER})
        (ok true)
    )
)

