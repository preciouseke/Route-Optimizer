;; Smart Logistics Delivery Optimization Protocol
;; An intelligent reward distribution system that incentivizes delivery drivers
;; to optimize their routes through efficient fuel usage, time management, and 
;; distance optimization. Drivers earn STX rewards based on performance metrics
;; with bonus multipliers for exceptional efficiency scores.

;; ERROR CODES
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-DUPLICATE-ENTRY (err u102))
(define-constant ERR-INVALID-PARAMETER (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-METRICS-CALCULATION-FAILED (err u105))
(define-constant ERR-PERMISSION-DENIED (err u106))
(define-constant ERR-DELIVERY-INCOMPLETE (err u107))
(define-constant ERR-LIST-CAPACITY-EXCEEDED (err u108))
(define-constant ERR-OVERFLOW-RISK (err u109))

;; CONFIGURATION CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant micro-stx-per-reward u1000000)
(define-constant maximum-route-history u100)
(define-constant percentage-multiplier u100)
(define-constant distance-weight u40)
(define-constant time-weight u40)
(define-constant fuel-weight u20)
(define-constant elite-performance-threshold u90)
(define-constant excellent-performance-threshold u80)
(define-constant elite-bonus-multiplier u150)
(define-constant excellent-bonus-multiplier u125)
(define-constant standard-multiplier u100)
(define-constant maximum-efficiency-score u100)
(define-constant fuel-efficiency-baseline u1000)

;; Safety limits to prevent overflow and invalid data
(define-constant max-distance-meters u100000000) ;; 100,000 km
(define-constant max-duration-minutes u100000) ;; ~69 days
(define-constant max-fuel-units u1000000)

;; STATE VARIABLES
(define-data-var available-reward-balance uint u0)
(define-data-var minimum-qualifying-efficiency uint u70)
(define-data-var standard-reward-payment uint u1000000)
(define-data-var global-delivery-counter uint u0)

;; DATA STRUCTURES

;; Driver profile with comprehensive performance tracking
(define-map registered-drivers
    principal
    {
        driver-full-name: (string-ascii 50),
        completed-delivery-count: uint,
        accumulated-earnings: uint,
        performance-efficiency-average: uint,
        account-status-active: bool,
        enrollment-block-height: uint
    }
)

;; Detailed delivery route information
(define-map delivery-assignments
    uint
    {
        assigned-driver-address: principal,
        origin-address: (string-ascii 100),
        destination-address: (string-ascii 100),
        estimated-distance-meters: uint,
        recorded-distance-meters: uint,
        estimated-duration-minutes: uint,
        recorded-duration-minutes: uint,
        fuel-consumption-units: uint,
        calculated-efficiency-percentage: uint,
        earned-reward-amount: uint,
        delivery-status-complete: bool,
        finalization-block-height: uint
    }
)

;; Driver's delivery history tracking
(define-map driver-delivery-history
    principal
    (list 100 uint)
)

;; READ-ONLY QUERY FUNCTIONS

(define-read-only (fetch-driver-profile (driver-address principal))
    (map-get? registered-drivers driver-address)
)

(define-read-only (fetch-delivery-details (delivery-identifier uint))
    (map-get? delivery-assignments delivery-identifier)
)

(define-read-only (fetch-driver-delivery-list (driver-address principal))
    (default-to (list) (map-get? driver-delivery-history driver-address))
)

(define-read-only (get-current-reward-pool-balance)
    (ok (var-get available-reward-balance))
)

(define-read-only (get-efficiency-requirement-threshold)
    (ok (var-get minimum-qualifying-efficiency))
)

(define-read-only (get-standard-payment-amount)
    (ok (var-get standard-reward-payment))
)

(define-read-only (get-total-completed-deliveries)
    (ok (var-get global-delivery-counter))
)

(define-read-only (is-driver-registered (driver-address principal))
    (ok (is-some (map-get? registered-drivers driver-address)))
)

;; CALCULATION UTILITIES

(define-read-only (compute-delivery-efficiency-score 
    (planned-distance-value uint)
    (actual-distance-value uint)
    (planned-time-value uint)
    (actual-time-value uint)
    (fuel-consumed-value uint))
    (let
        (
            (distance-performance-ratio 
                (if (and (> actual-distance-value u0) (> planned-distance-value u0))
                    (if (<= planned-distance-value actual-distance-value)
                        (/ (* planned-distance-value percentage-multiplier) actual-distance-value)
                        percentage-multiplier) ;; Cap at 100% if actual is better than planned
                    u0))
            (time-performance-ratio 
                (if (and (> actual-time-value u0) (> planned-time-value u0))
                    (if (<= planned-time-value actual-time-value)
                        (/ (* planned-time-value percentage-multiplier) actual-time-value)
                        percentage-multiplier) ;; Cap at 100% if actual is better than planned
                    u0))
            (fuel-performance-ratio 
                (if (> fuel-consumed-value u0)
                    (let ((ratio (/ (* fuel-efficiency-baseline percentage-multiplier) fuel-consumed-value)))
                        (if (> ratio percentage-multiplier) percentage-multiplier ratio))
                    u0))
            (weighted-performance-score 
                (/ (+ 
                    (* distance-performance-ratio distance-weight)
                    (* time-performance-ratio time-weight)
                    (* fuel-performance-ratio fuel-weight)
                ) percentage-multiplier))
        )
        (ok (if (> weighted-performance-score maximum-efficiency-score) 
                maximum-efficiency-score 
                weighted-performance-score))
    )
)

(define-read-only (compute-performance-based-reward (efficiency-percentage uint))
    (let
        (
            (base-payment-amount (var-get standard-reward-payment))
            (performance-bonus-rate 
                (if (>= efficiency-percentage elite-performance-threshold)
                    elite-bonus-multiplier
                    (if (>= efficiency-percentage excellent-performance-threshold)
                        excellent-bonus-multiplier
                        standard-multiplier)))
            (final-reward-calculation (/ (* base-payment-amount performance-bonus-rate) percentage-multiplier))
        )
        (ok final-reward-calculation)
    )
)
;; DRIVER MANAGEMENT FUNCTIONS
(define-public (enroll-new-driver (driver-name (string-ascii 50)))
    (let
        (
            (registering-driver tx-sender)
        )
        (asserts! (is-none (map-get? registered-drivers registering-driver)) ERR-DUPLICATE-ENTRY)
        (asserts! (> (len driver-name) u0) ERR-INVALID-PARAMETER)
        (ok (map-set registered-drivers registering-driver {
            driver-full-name: driver-name,
            completed-delivery-count: u0,
            accumulated-earnings: u0,
            performance-efficiency-average: u0,
            account-status-active: true,
            enrollment-block-height: stacks-block-height
        }))
    )
)

(define-public (modify-driver-account-status (target-driver-address principal) (new-status-active bool))
    (let
        (
            ;; Fetch and validate that target address exists - this checks the principal
            (existing-driver-record (unwrap! (map-get? registered-drivers target-driver-address) ERR-RESOURCE-NOT-FOUND))
            (current-status (get account-status-active existing-driver-record))
            ;; Extract the driver address from the validated record
            (validated-driver-address target-driver-address)
            ;; Create a validated status variable
            (validated-status new-status-active)
        )
        ;; Only admin can modify status
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        ;; Ensure we're actually changing something
        (asserts! (not (is-eq current-status validated-status)) ERR-INVALID-PARAMETER)
        ;; Update with the validated variables
        (ok (map-set registered-drivers validated-driver-address 
            (merge existing-driver-record { account-status-active: validated-status })
        ))
    )
)

;; DELIVERY ROUTE MANAGEMENT

(define-public (initiate-delivery-assignment
    (pickup-location (string-ascii 100))
    (dropoff-location (string-ascii 100))
    (projected-distance uint)
    (projected-duration uint))
    (let
        (
            (requesting-driver tx-sender)
            (driver-profile-data (unwrap! (map-get? registered-drivers requesting-driver) ERR-RESOURCE-NOT-FOUND))
            ;; Increment counter BEFORE using it to ensure unique IDs
            (current-counter (var-get global-delivery-counter))
            (new-delivery-id (+ current-counter u1))
        )
        (asserts! (get account-status-active driver-profile-data) ERR-PERMISSION-DENIED)
        (asserts! (and (> projected-distance u0) (> projected-duration u0)) ERR-INVALID-PARAMETER)
        ;; Validate against maximum limits
        (asserts! (<= projected-distance max-distance-meters) ERR-INVALID-PARAMETER)
        (asserts! (<= projected-duration max-duration-minutes) ERR-INVALID-PARAMETER)
        (asserts! (> (len pickup-location) u0) ERR-INVALID-PARAMETER)
        (asserts! (> (len dropoff-location) u0) ERR-INVALID-PARAMETER)
        
        ;; Set counter BEFORE creating delivery to ensure atomicity
        (var-set global-delivery-counter new-delivery-id)
        
        (map-set delivery-assignments new-delivery-id {
            assigned-driver-address: requesting-driver,
            origin-address: pickup-location,
            destination-address: dropoff-location,
            estimated-distance-meters: projected-distance,
            recorded-distance-meters: u0,
            estimated-duration-minutes: projected-duration,
            recorded-duration-minutes: u0,
            fuel-consumption-units: u0,
            calculated-efficiency-percentage: u0,
            earned-reward-amount: u0,
            delivery-status-complete: false,
            finalization-block-height: u0
        })
        
        (ok new-delivery-id)
    )
)

(define-public (finalize-delivery-and-distribute-reward
    (delivery-id-to-complete uint)
    (actual-distance-traveled uint)
    (actual-duration-taken uint)
    (total-fuel-used uint))
    (let
        (
            (delivery-record (unwrap! (map-get? delivery-assignments delivery-id-to-complete) ERR-RESOURCE-NOT-FOUND))
            (completing-driver-address (get assigned-driver-address delivery-record))
            (driver-profile (unwrap! (map-get? registered-drivers completing-driver-address) ERR-RESOURCE-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender completing-driver-address) ERR-PERMISSION-DENIED)
        (asserts! (not (get delivery-status-complete delivery-record)) ERR-DUPLICATE-ENTRY)
        (asserts! (and (> actual-distance-traveled u0) (> actual-duration-taken u0) (> total-fuel-used u0)) ERR-INVALID-PARAMETER)
        ;; Validate against maximum limits
        (asserts! (<= actual-distance-traveled max-distance-meters) ERR-INVALID-PARAMETER)
        (asserts! (<= actual-duration-taken max-duration-minutes) ERR-INVALID-PARAMETER)
        (asserts! (<= total-fuel-used max-fuel-units) ERR-INVALID-PARAMETER)
        
        (let
            (
                (performance-score (unwrap! (compute-delivery-efficiency-score
                    (get estimated-distance-meters delivery-record)
                    actual-distance-traveled
                    (get estimated-duration-minutes delivery-record)
                    actual-duration-taken
                    total-fuel-used) ERR-METRICS-CALCULATION-FAILED))
                (calculated-payment (unwrap! (compute-performance-based-reward performance-score) ERR-METRICS-CALCULATION-FAILED))
            )
            (asserts! (>= (var-get available-reward-balance) calculated-payment) ERR-INSUFFICIENT-FUNDS)
            
            ;; Update delivery record with completion data
            (map-set delivery-assignments delivery-id-to-complete
                (merge delivery-record {
                    recorded-distance-meters: actual-distance-traveled,
                    recorded-duration-minutes: actual-duration-taken,
                    fuel-consumption-units: total-fuel-used,
                    calculated-efficiency-percentage: performance-score,
                    earned-reward-amount: calculated-payment,
                    delivery-status-complete: true,
                    finalization-block-height: stacks-block-height
                })
            )
            
            ;; Recalculate and update driver statistics
            (let
                (
                    (updated-delivery-count (+ (get completed-delivery-count driver-profile) u1))
                    (current-avg (get performance-efficiency-average driver-profile))
                    (current-count (get completed-delivery-count driver-profile))
                    (updated-total-earnings (+ (get accumulated-earnings driver-profile) calculated-payment))
                    ;; Safe average calculation to prevent overflow
                    (recalculated-average-efficiency 
                        (if (is-eq current-count u0)
                            performance-score
                            (/ (+ (* current-avg current-count) performance-score) updated-delivery-count)))
                )
                (map-set registered-drivers completing-driver-address
                    (merge driver-profile {
                        completed-delivery-count: updated-delivery-count,
                        accumulated-earnings: updated-total-earnings,
                        performance-efficiency-average: recalculated-average-efficiency
                    })
                )
            )
            
            ;; Append delivery to driver's history with better error handling
            (let
                (
                    (existing-delivery-list (default-to (list) (map-get? driver-delivery-history completing-driver-address)))
                    (list-length (len existing-delivery-list))
                )
                ;; Only add if not at capacity
                (if (< list-length maximum-route-history)
                    (map-set driver-delivery-history completing-driver-address 
                        (unwrap! (as-max-len? (append existing-delivery-list delivery-id-to-complete) u100) 
                            ERR-LIST-CAPACITY-EXCEEDED))
                    true ;; Silently skip if at capacity
                )
            )
            
            ;; Update reward pool balance
            (var-set available-reward-balance (- (var-get available-reward-balance) calculated-payment))
            
            ;; Process payment if efficiency meets threshold
            (if (>= performance-score (var-get minimum-qualifying-efficiency))
                (begin
                    (try! (as-contract (stx-transfer? calculated-payment tx-sender completing-driver-address)))
                    (ok { 
                        delivery-id: delivery-id-to-complete, 
                        efficiency: performance-score, 
                        reward: calculated-payment, 
                        payment-processed: true 
                    })
                )
                (ok { 
                    delivery-id: delivery-id-to-complete, 
                    efficiency: performance-score, 
                    reward: u0, 
                    payment-processed: false 
                })
            )
        )
    )
)

;; REWARD POOL MANAGEMENT

(define-public (deposit-funds-to-reward-pool (contribution-amount uint))
    (begin
        (asserts! (> contribution-amount u0) ERR-INVALID-PARAMETER)
        ;; Check for potential overflow
        (asserts! (<= contribution-amount (- u340282366920938463463374607431768211455 (var-get available-reward-balance))) ERR-OVERFLOW-RISK)
        (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
        (var-set available-reward-balance (+ (var-get available-reward-balance) contribution-amount))
        (ok true)
    )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (adjust-minimum-efficiency-requirement (new-threshold-percentage uint))
    (begin
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (<= new-threshold-percentage maximum-efficiency-score) ERR-INVALID-PARAMETER)
        (asserts! (> new-threshold-percentage u0) ERR-INVALID-PARAMETER)
        (var-set minimum-qualifying-efficiency new-threshold-percentage)
        (ok true)
    )
)

(define-public (update-standard-reward-payment (new-payment-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> new-payment-amount u0) ERR-INVALID-PARAMETER)
        (var-set standard-reward-payment new-payment-amount)
        (ok true)
    )
)

(define-public (withdraw-excess-pool-funds (withdrawal-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> withdrawal-amount u0) ERR-INVALID-PARAMETER)
        (asserts! (<= withdrawal-amount (var-get available-reward-balance)) ERR-INSUFFICIENT-FUNDS)
        (try! (as-contract (stx-transfer? withdrawal-amount tx-sender contract-administrator)))
        (var-set available-reward-balance (- (var-get available-reward-balance) withdrawal-amount))
        (ok true)
    )
)