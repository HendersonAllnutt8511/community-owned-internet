;; Community-Owned Internet - Bandwidth Sharing Contract
;; Manages fair sharing of internet bandwidth among community members
;; Tracks usage patterns, implements fair use policies, coordinates technical maintenance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_AMOUNT (err u402))
(define-constant ERR_INSUFFICIENT_BALANCE (err u403))
(define-constant ERR_PROVIDER_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_REGISTERED (err u405))
(define-constant ERR_INVALID_USAGE (err u406))
(define-constant ERR_MAINTENANCE_ACTIVE (err u407))

;; Data Variables
(define-data-var total-bandwidth-capacity uint u0)
(define-data-var total-active-providers uint u0)
(define-data-var maintenance-mode bool false)
(define-data-var fair-use-limit uint u10000) ;; MB per day
(define-data-var compensation-rate uint u100) ;; microSTX per MB shared

;; Data Maps
(define-map bandwidth-providers principal {
    capacity: uint,
    shared-amount: uint,
    earned-compensation: uint,
    is-active: bool,
    maintenance-schedule: uint,
    quality-rating: uint
})

(define-map user-usage principal {
    daily-usage: uint,
    total-usage: uint,
    last-reset: uint,
    fair-use-violations: uint,
    is-suspended: bool
})

(define-map usage-history {
    user: principal,
    day: uint
} {
    bandwidth-used: uint,
    peak-usage: uint,
    quality-score: uint
})

(define-map maintenance-requests uint {
    provider: principal,
    request-type: (string-ascii 50),
    priority: uint,
    status: (string-ascii 20),
    scheduled-time: uint,
    estimated-duration: uint
})

(define-data-var next-maintenance-id uint u1)

;; Provider Management Functions
(define-public (register-provider (capacity uint))
    (begin
        (asserts! (> capacity u0) ERR_INVALID_AMOUNT)
        (asserts! (is-none (map-get? bandwidth-providers tx-sender)) ERR_ALREADY_REGISTERED)
        (map-set bandwidth-providers tx-sender {
            capacity: capacity,
            shared-amount: u0,
            earned-compensation: u0,
            is-active: true,
            maintenance-schedule: u0,
            quality-rating: u100
        })
        (var-set total-bandwidth-capacity (+ (var-get total-bandwidth-capacity) capacity))
        (var-set total-active-providers (+ (var-get total-active-providers) u1))
        (ok true)
    )
)

(define-public (update-provider-capacity (new-capacity uint))
    (let ((provider-data (unwrap! (map-get? bandwidth-providers tx-sender) ERR_PROVIDER_NOT_FOUND)))
        (asserts! (> new-capacity u0) ERR_INVALID_AMOUNT)
        (var-set total-bandwidth-capacity 
            (+ (- (var-get total-bandwidth-capacity) (get capacity provider-data)) new-capacity))
        (map-set bandwidth-providers tx-sender 
            (merge provider-data { capacity: new-capacity }))
        (ok true)
    )
)

(define-public (deactivate-provider)
    (let ((provider-data (unwrap! (map-get? bandwidth-providers tx-sender) ERR_PROVIDER_NOT_FOUND)))
        (asserts! (get is-active provider-data) ERR_UNAUTHORIZED)
        (map-set bandwidth-providers tx-sender 
            (merge provider-data { is-active: false }))
        (var-set total-bandwidth-capacity 
            (- (var-get total-bandwidth-capacity) (get capacity provider-data)))
        (var-set total-active-providers (- (var-get total-active-providers) u1))
        (ok true)
    )
)

;; Usage Tracking Functions
(define-public (record-usage (bandwidth-used uint))
    (begin
        (asserts! (> bandwidth-used u0) ERR_INVALID_USAGE)
        (asserts! (not (var-get maintenance-mode)) ERR_MAINTENANCE_ACTIVE)
        (let (
            (current-day (/ stacks-block-height u144)) ;; Approximate daily blocks
            (user-data (default-to 
                { daily-usage: u0, total-usage: u0, last-reset: current-day, fair-use-violations: u0, is-suspended: false }
                (map-get? user-usage tx-sender)
            ))
        )
            (let (
                (new-daily-usage (if (> current-day (get last-reset user-data))
                    bandwidth-used
                    (+ (get daily-usage user-data) bandwidth-used)
                ))
                (new-total-usage (+ (get total-usage user-data) bandwidth-used))
                (violations (if (> new-daily-usage (var-get fair-use-limit))
                    (+ (get fair-use-violations user-data) u1)
                    (get fair-use-violations user-data)
                ))
            )
                (map-set user-usage tx-sender {
                    daily-usage: new-daily-usage,
                    total-usage: new-total-usage,
                    last-reset: current-day,
                    fair-use-violations: violations,
                    is-suspended: (> violations u3)
                })
                (map-set usage-history 
                    { user: tx-sender, day: current-day }
                    {
                        bandwidth-used: bandwidth-used,
                        peak-usage: (max bandwidth-used 
                            (get bandwidth-used 
                                (default-to { bandwidth-used: u0, peak-usage: u0, quality-score: u0 }
                                    (map-get? usage-history { user: tx-sender, day: current-day })
                                )
                            )
                        ),
                        quality-score: u100
                    }
                )
                (ok true)
            )
        )
    )
)

(define-public (distribute-compensation)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (let (
            (total-capacity (var-get total-bandwidth-capacity))
            (compensation-pool (* total-capacity (var-get compensation-rate)))
        )
            (ok compensation-pool)
        )
    )
)

;; Maintenance Coordination Functions
(define-public (schedule-maintenance (request-type (string-ascii 50)) (priority uint) (scheduled-time uint) (duration uint))
    (let (
        (provider-data (unwrap! (map-get? bandwidth-providers tx-sender) ERR_PROVIDER_NOT_FOUND))
        (maintenance-id (var-get next-maintenance-id))
    )
        (asserts! (get is-active provider-data) ERR_UNAUTHORIZED)
        (asserts! (and (>= priority u1) (<= priority u5)) ERR_INVALID_AMOUNT)
        (map-set maintenance-requests maintenance-id {
            provider: tx-sender,
            request-type: request-type,
            priority: priority,
            status: "scheduled",
            scheduled-time: scheduled-time,
            estimated-duration: duration
        })
        (var-set next-maintenance-id (+ maintenance-id u1))
        (ok maintenance-id)
    )
)

(define-public (complete-maintenance (maintenance-id uint))
    (let (
        (maintenance-req (unwrap! (map-get? maintenance-requests maintenance-id) ERR_PROVIDER_NOT_FOUND))
        (provider-data (unwrap! (map-get? bandwidth-providers (get provider maintenance-req)) ERR_PROVIDER_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get provider maintenance-req)) ERR_UNAUTHORIZED)
        (map-set maintenance-requests maintenance-id 
            (merge maintenance-req { status: "completed" }))
        (map-set bandwidth-providers (get provider maintenance-req)
            (merge provider-data { quality-rating: (min u100 (+ (get quality-rating provider-data) u5)) }))
        (ok true)
    )
)

;; Quality Management Functions
(define-public (update-quality-rating (provider principal) (new-rating uint))
    (let ((provider-data (unwrap! (map-get? bandwidth-providers provider) ERR_PROVIDER_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-rating u100) ERR_INVALID_AMOUNT)
        (map-set bandwidth-providers provider 
            (merge provider-data { quality-rating: new-rating }))
        (ok true)
    )
)

;; Administrative Functions
(define-public (set-maintenance-mode (active bool))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set maintenance-mode active)
        (ok true)
    )
)

(define-public (update-fair-use-limit (new-limit uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> new-limit u0) ERR_INVALID_AMOUNT)
        (var-set fair-use-limit new-limit)
        (ok true)
    )
)

(define-public (update-compensation-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> new-rate u0) ERR_INVALID_AMOUNT)
        (var-set compensation-rate new-rate)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-provider-info (provider principal))
    (map-get? bandwidth-providers provider)
)

(define-read-only (get-user-usage (user principal))
    (map-get? user-usage user)
)

(define-read-only (get-network-stats)
    {
        total-capacity: (var-get total-bandwidth-capacity),
        active-providers: (var-get total-active-providers),
        fair-use-limit: (var-get fair-use-limit),
        compensation-rate: (var-get compensation-rate),
        maintenance-mode: (var-get maintenance-mode)
    }
)

(define-read-only (get-maintenance-request (id uint))
    (map-get? maintenance-requests id)
)

(define-read-only (get-usage-history (user principal) (day uint))
    (map-get? usage-history { user: user, day: day })
)

;; Helper Functions
(define-private (max (a uint) (b uint))
    (if (> a b) a b)
)

(define-private (min (a uint) (b uint))
    (if (< a b) a b)
)


