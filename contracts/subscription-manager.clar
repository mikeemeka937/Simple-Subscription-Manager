;; ===========================================
;; SIMPLE SUBSCRIPTION MANAGER
;; ===========================================
;; A production-ready recurring payment system for digital services
;; with automatic renewals and comprehensive usage tracking.

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SUBSCRIPTION_NOT_FOUND (err u101))
(define-constant ERR_SUBSCRIPTION_EXPIRED (err u102))
(define-constant ERR_SUBSCRIPTION_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_INVALID_PERIOD (err u105))
(define-constant ERR_SERVICE_NOT_FOUND (err u106))
(define-constant ERR_INVALID_USAGE_LIMIT (err u107))
(define-constant ERR_USAGE_LIMIT_EXCEEDED (err u108))
(define-constant ERR_RENEWAL_FAILED (err u109))

;; Subscription periods in blocks (assuming ~10 min block time)
(define-constant PERIOD_MONTHLY u4320)   ;; ~30 days
(define-constant PERIOD_QUARTERLY u12960) ;; ~90 days
(define-constant PERIOD_YEARLY u52560)   ;; ~365 days

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Service plans available for subscription
(define-map services
  { service-id: uint }
  {
    name: (string-ascii 50),
    price-per-period: uint,
    period-length: uint,
    usage-limit: uint,
    is-active: bool,
    created-at: uint
  }
)

;; User subscriptions
(define-map subscriptions
  { user: principal, service-id: uint }
  {
    start-block: uint,
    end-block: uint,
    auto-renew: bool,
    total-paid: uint,
    usage-count: uint,
    last-payment-block: uint,
    is-active: bool
  }
)

;; Usage tracking for current period
(define-map usage-tracking
  { user: principal, service-id: uint, period-start: uint }
  {
    usage-count: uint,
    last-usage-block: uint
  }
)

;; Revenue tracking
(define-map service-revenue
  { service-id: uint }
  {
    total-revenue: uint,
    active-subscribers: uint,
    total-subscribers: uint
  }
)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var next-service-id uint u1)
(define-data-var total-revenue uint u0)
(define-data-var platform-fee-rate uint u500) ;; 5% = 500/10000

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (get-current-period-start (period-length uint))
  (let ((current-block burn-block-height))
    (- current-block (mod current-block period-length))
  )
)

(define-private (is-subscription-active (user principal) (service-id uint))
  (match (map-get? subscriptions { user: user, service-id: service-id })
    subscription-data (and
      (get is-active subscription-data)
      (> (get end-block subscription-data) burn-block-height)
    )
    false
  )
)

(define-private (update-revenue-tracking (service-id uint) (amount uint) (is-new-subscriber bool))
  (let (
    (current-revenue (default-to
      { total-revenue: u0, active-subscribers: u0, total-subscribers: u0 }
      (map-get? service-revenue { service-id: service-id })
    ))
  )
    (map-set service-revenue
      { service-id: service-id }
      {
        total-revenue: (+ (get total-revenue current-revenue) amount),
        active-subscribers: (if is-new-subscriber
          (+ (get active-subscribers current-revenue) u1)
          (get active-subscribers current-revenue)
        ),
        total-subscribers: (if is-new-subscriber
          (+ (get total-subscribers current-revenue) u1)
          (get total-subscribers current-revenue)
        )
      }
    )
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - SERVICE MANAGEMENT
;; ===========================================

(define-public (create-service
  (name (string-ascii 50))
  (price-per-period uint)
  (period-length uint)
  (usage-limit uint)
)
  (let ((service-id (var-get next-service-id)))
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (or
      (is-eq period-length PERIOD_MONTHLY)
      (is-eq period-length PERIOD_QUARTERLY)
      (is-eq period-length PERIOD_YEARLY)
    ) ERR_INVALID_PERIOD)
    (asserts! (> usage-limit u0) ERR_INVALID_USAGE_LIMIT)

    (map-set services
      { service-id: service-id }
      {
        name: name,
        price-per-period: price-per-period,
        period-length: period-length,
        usage-limit: usage-limit,
        is-active: true,
        created-at: burn-block-height
      }
    )

    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

(define-public (update-service-status (service-id uint) (is-active bool))
  (let (
    (service-data (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
  )
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)

    (map-set services
      { service-id: service-id }
      (merge service-data { is-active: is-active })
    )
    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - SUBSCRIPTION MANAGEMENT
;; ===========================================

(define-public (subscribe (service-id uint) (auto-renew bool))
  (let (
    (service-data (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
    (price (get price-per-period service-data))
    (period-length (get period-length service-data))
    (current-block burn-block-height)
    (end-block (+ current-block period-length))
    (platform-fee (calculate-platform-fee price))
    (service-payment (- price platform-fee))
  )
    (asserts! (get is-active service-data) ERR_SERVICE_NOT_FOUND)
    (asserts! (is-none (map-get? subscriptions { user: tx-sender, service-id: service-id }))
      ERR_SUBSCRIPTION_ALREADY_EXISTS)

    ;; Transfer payment
    (try! (stx-transfer? price tx-sender (as-contract tx-sender)))

    ;; Create subscription
    (map-set subscriptions
      { user: tx-sender, service-id: service-id }
      {
        start-block: current-block,
        end-block: end-block,
        auto-renew: auto-renew,
        total-paid: price,
        usage-count: u0,
        last-payment-block: current-block,
        is-active: true
      }
    )

    ;; Update revenue tracking
    (update-revenue-tracking service-id price true)
    (var-set total-revenue (+ (var-get total-revenue) platform-fee))

    (ok true)
  )
)

(define-public (renew-subscription (user principal) (service-id uint))
  (let (
    (subscription-data (unwrap! (map-get? subscriptions { user: user, service-id: service-id })
      ERR_SUBSCRIPTION_NOT_FOUND))
    (service-data (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
    (price (get price-per-period service-data))
    (period-length (get period-length service-data))
    (current-block burn-block-height)
    (new-end-block (+ (get end-block subscription-data) period-length))
    (platform-fee (calculate-platform-fee price))
  )
    (asserts! (get is-active service-data) ERR_SERVICE_NOT_FOUND)
    (asserts! (get is-active subscription-data) ERR_SUBSCRIPTION_EXPIRED)

    ;; Check if renewal is needed (within grace period of 100 blocks)
    (asserts! (< burn-block-height (+ (get end-block subscription-data) u100))
      ERR_SUBSCRIPTION_EXPIRED)

    ;; Transfer payment from user
    (try! (stx-transfer? price user (as-contract tx-sender)))

    ;; Update subscription
    (map-set subscriptions
      { user: user, service-id: service-id }
      (merge subscription-data {
        end-block: new-end-block,
        total-paid: (+ (get total-paid subscription-data) price),
        last-payment-block: current-block,
        usage-count: u0  ;; Reset usage for new period
      })
    )

    ;; Update revenue tracking
    (update-revenue-tracking service-id price false)
    (var-set total-revenue (+ (var-get total-revenue) platform-fee))

    (ok true)
  )
)

(define-public (cancel-subscription (service-id uint))
  (let (
    (subscription-data (unwrap! (map-get? subscriptions { user: tx-sender, service-id: service-id })
      ERR_SUBSCRIPTION_NOT_FOUND))
  )
    (asserts! (get is-active subscription-data) ERR_SUBSCRIPTION_NOT_FOUND)

    (map-set subscriptions
      { user: tx-sender, service-id: service-id }
      (merge subscription-data {
        auto-renew: false,
        is-active: false
      })
    )

    ;; Update active subscriber count
    (let (
      (revenue-data (unwrap! (map-get? service-revenue { service-id: service-id })
        ERR_SERVICE_NOT_FOUND))
    )
      (map-set service-revenue
        { service-id: service-id }
        (merge revenue-data {
          active-subscribers: (if (> (get active-subscribers revenue-data) u0)
            (- (get active-subscribers revenue-data) u1)
            u0
          )
        })
      )
    )

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - USAGE TRACKING
;; ===========================================

(define-public (record-usage (user principal) (service-id uint))
  (let (
    (subscription-data (unwrap! (map-get? subscriptions { user: user, service-id: service-id })
      ERR_SUBSCRIPTION_NOT_FOUND))
    (service-data (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
    (current-block burn-block-height)
    (period-start (get-current-period-start (get period-length service-data)))
    (current-usage (default-to
      { usage-count: u0, last-usage-block: u0 }
      (map-get? usage-tracking { user: user, service-id: service-id, period-start: period-start })
    ))
  )
    (asserts! (is-subscription-active user service-id) ERR_SUBSCRIPTION_EXPIRED)
    (asserts! (< (get usage-count current-usage) (get usage-limit service-data))
      ERR_USAGE_LIMIT_EXCEEDED)

    ;; Update usage tracking
    (map-set usage-tracking
      { user: user, service-id: service-id, period-start: period-start }
      {
        usage-count: (+ (get usage-count current-usage) u1),
        last-usage-block: current-block
      }
    )

    ;; Update subscription usage count
    (map-set subscriptions
      { user: user, service-id: service-id }
      (merge subscription-data {
        usage-count: (+ (get usage-count subscription-data) u1)
      })
    )

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - ADMIN
;; ===========================================

(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_UNAUTHORIZED) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= amount (var-get total-revenue)) ERR_INSUFFICIENT_PAYMENT)

    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (var-set total-revenue (- (var-get total-revenue) amount))
    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-subscription (user principal) (service-id uint))
  (map-get? subscriptions { user: user, service-id: service-id })
)

(define-read-only (get-usage-data (user principal) (service-id uint))
  (let (
    (service-data (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
    (period-start (get-current-period-start (get period-length service-data)))
  )
    (ok (map-get? usage-tracking { user: user, service-id: service-id, period-start: period-start }))
  )
)

(define-read-only (get-service-revenue (service-id uint))
  (map-get? service-revenue { service-id: service-id })
)

(define-read-only (is-subscription-valid (user principal) (service-id uint))
  (is-subscription-active user service-id)
)

(define-read-only (get-remaining-usage (user principal) (service-id uint))
  (match (map-get? services { service-id: service-id })
    service-data
    (let (
      (period-start (get-current-period-start (get period-length service-data)))
      (usage-data (default-to
        { usage-count: u0, last-usage-block: u0 }
        (map-get? usage-tracking { user: user, service-id: service-id, period-start: period-start })
      ))
    )
      (ok (- (get usage-limit service-data) (get usage-count usage-data)))
    )
    ERR_SERVICE_NOT_FOUND
  )
)

(define-read-only (get-platform-stats)
  {
    total-revenue: (var-get total-revenue),
    platform-fee-rate: (var-get platform-fee-rate),
    next-service-id: (var-get next-service-id),
    current-block: burn-block-height
  }
)

(define-read-only (needs-renewal (user principal) (service-id uint))
  (match (map-get? subscriptions { user: user, service-id: service-id })
    subscription-data
    (and
      (get is-active subscription-data)
      (get auto-renew subscription-data)
      (<= (get end-block subscription-data) (+ burn-block-height u100))
    )
    false
  )
)

;; ===========================================
;; INITIALIZATION
;; ===========================================

;; Contract initializes with no services
;; Services must be created by contract owner
