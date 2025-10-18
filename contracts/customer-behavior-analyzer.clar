;; Customer Behavior Analyzer Contract
;; Analyzes retail customer behavior and shopping patterns, tracks purchase history,
;; identifies preferences, predicts future behavior, and enables personalized marketing strategies

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-invalid-params (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant min-purchase-amount u1)
(define-constant max-category-id u1000)

;; Data Variables
(define-data-var total-customers uint u0)
(define-data-var total-transactions uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var analytics-enabled bool true)

;; Customer Profile Structure
(define-map customers
    { customer-id: uint }
    {
        wallet-address: principal,
        registration-date: uint,
        total-spent: uint,
        transaction-count: uint,
        preferred-categories: (list 10 uint),
        loyalty-score: uint,
        privacy-settings: uint,
        last-activity: uint,
        customer-tier: (string-ascii 20),
        marketing-consent: bool
    }
)

;; Transaction History
(define-map transactions
    { transaction-id: uint }
    {
        customer-id: uint,
        amount: uint,
        category-id: uint,
        product-id: uint,
        timestamp: uint,
        channel: (string-ascii 20),
        discount-used: uint,
        season: (string-ascii 20),
        payment-method: (string-ascii 20)
    }
)

;; Category Analytics
(define-map category-analytics
    { category-id: uint }
    {
        total-sales: uint,
        transaction-count: uint,
        avg-order-value: uint,
        top-customers: (list 5 uint),
        seasonal-trends: (list 4 uint),
        conversion-rate: uint
    }
)

;; Customer Behavior Patterns
(define-map behavior-patterns
    { customer-id: uint }
    {
        avg-order-value: uint,
        purchase-frequency: uint,
        preferred-channels: (list 3 (string-ascii 20)),
        seasonal-activity: (list 4 uint),
        discount-sensitivity: uint,
        brand-loyalty: uint,
        churn-risk: uint,
        next-purchase-prediction: uint
    }
)

;; Marketing Segments
(define-map marketing-segments
    { segment-id: uint }
    {
        segment-name: (string-ascii 50),
        customer-count: uint,
        avg-value: uint,
        characteristics: (list 5 uint),
        campaign-response-rate: uint,
        recommended-strategies: (list 3 (string-ascii 30))
    }
)

;; Customer Segment Assignments
(define-map customer-segments
    { customer-id: uint }
    { segment-ids: (list 3 uint) }
)

;; Public Functions

;; Register new customer
(define-public (register-customer (customer-id uint) (wallet principal) (privacy-settings uint))
    (let (
        (current-block-height stacks-block-height)
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? customers { customer-id: customer-id })) (err u105))
        
        (map-set customers 
            { customer-id: customer-id }
            {
                wallet-address: wallet,
                registration-date: current-block-height,
                total-spent: u0,
                transaction-count: u0,
                preferred-categories: (list),
                loyalty-score: u0,
                privacy-settings: privacy-settings,
                last-activity: current-block-height,
                customer-tier: "bronze",
                marketing-consent: false
            }
        )
        
        (var-set total-customers (+ (var-get total-customers) u1))
        (ok true)
    )
)

;; Record customer transaction
(define-public (record-transaction (transaction-id uint) (customer-id uint) (amount uint) (category-id uint) (product-id uint) (channel (string-ascii 20)) (payment-method (string-ascii 20)))
    (let (
        (customer (unwrap! (map-get? customers { customer-id: customer-id }) err-not-found))
        (current-block-height stacks-block-height)
        (season (determine-season current-block-height))
    )
        (asserts! (>= amount min-purchase-amount) err-invalid-amount)
        (asserts! (<= category-id max-category-id) err-invalid-params)
        
        ;; Record transaction
        (map-set transactions
            { transaction-id: transaction-id }
            {
                customer-id: customer-id,
                amount: amount,
                category-id: category-id,
                product-id: product-id,
                timestamp: current-block-height,
                channel: channel,
                discount-used: u0,
                season: season,
                payment-method: payment-method
            }
        )
        
        ;; Update customer profile
        (map-set customers
            { customer-id: customer-id }
            (merge customer {
                total-spent: (+ (get total-spent customer) amount),
                transaction-count: (+ (get transaction-count customer) u1),
                last-activity: current-block-height
            })
        )
        
        ;; Update platform metrics
        (var-set total-transactions (+ (var-get total-transactions) u1))
        (var-set platform-revenue (+ (var-get platform-revenue) amount))
        
        ;; Update category analytics
        (update-category-analytics category-id amount)
        
        ;; Update behavior patterns
        (update-behavior-patterns customer-id)
        
        (ok true)
    )
)

;; Update marketing consent
(define-public (update-marketing-consent (customer-id uint) (consent bool))
    (let (
        (customer (unwrap! (map-get? customers { customer-id: customer-id }) err-not-found))
    )
        (asserts! (is-eq tx-sender (get wallet-address customer)) err-owner-only)
        
        (map-set customers
            { customer-id: customer-id }
            (merge customer { marketing-consent: consent })
        )
        
        (ok true)
    )
)

;; Assign customer to marketing segment
(define-public (assign-customer-segment (customer-id uint) (segment-ids (list 3 uint)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? customers { customer-id: customer-id })) err-not-found)
        
        (map-set customer-segments
            { customer-id: customer-id }
            { segment-ids: segment-ids }
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get customer profile
(define-read-only (get-customer-profile (customer-id uint))
    (map-get? customers { customer-id: customer-id })
)

;; Get customer behavior patterns
(define-read-only (get-behavior-patterns (customer-id uint))
    (map-get? behavior-patterns { customer-id: customer-id })
)

;; Get transaction details
(define-read-only (get-transaction (transaction-id uint))
    (map-get? transactions { transaction-id: transaction-id })
)

;; Get category analytics
(define-read-only (get-category-analytics (category-id uint))
    (map-get? category-analytics { category-id: category-id })
)

;; Get customer segments
(define-read-only (get-customer-segments (customer-id uint))
    (map-get? customer-segments { customer-id: customer-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-customers: (var-get total-customers),
        total-transactions: (var-get total-transactions),
        platform-revenue: (var-get platform-revenue),
        analytics-enabled: (var-get analytics-enabled)
    }
)

;; Calculate customer lifetime value
(define-read-only (calculate-customer-ltv (customer-id uint))
    (match (map-get? customers { customer-id: customer-id })
        customer (
            let (
                (total-spent (get total-spent customer))
                (transaction-count (get transaction-count customer))
                (avg-order-value (if (> transaction-count u0) (/ total-spent transaction-count) u0))
            )
            (some {
                current-value: total-spent,
                avg-order-value: avg-order-value,
                predicted-ltv: (* avg-order-value u12) ;; Simplified prediction
            })
        )
        none
    )
)

;; Private Functions

;; Determine season based on block height
(define-private (determine-season (height uint))
    (let (
        (season-cycle (mod height u52560)) ;; Approximate blocks per year
    )
        (if (< season-cycle u13140)
            "spring"
            (if (< season-cycle u26280)
                "summer"
                (if (< season-cycle u39420)
                    "fall"
                    "winter"
                )
            )
        )
    )
)

;; Update category analytics
(define-private (update-category-analytics (category-id uint) (amount uint))
    (let (
        (existing (default-to 
            {
                total-sales: u0,
                transaction-count: u0,
                avg-order-value: u0,
                top-customers: (list),
                seasonal-trends: (list u0 u0 u0 u0),
                conversion-rate: u0
            }
            (map-get? category-analytics { category-id: category-id })
        ))
        (new-total-sales (+ (get total-sales existing) amount))
        (new-transaction-count (+ (get transaction-count existing) u1))
        (new-avg-order-value (/ new-total-sales new-transaction-count))
    )
        (map-set category-analytics
            { category-id: category-id }
            (merge existing {
                total-sales: new-total-sales,
                transaction-count: new-transaction-count,
                avg-order-value: new-avg-order-value
            })
        )
    )
)

;; Update customer behavior patterns
(define-private (update-behavior-patterns (customer-id uint))
    (let (
        (customer (unwrap-panic (map-get? customers { customer-id: customer-id })))
        (total-spent (get total-spent customer))
        (transaction-count (get transaction-count customer))
        (avg-order-value (if (> transaction-count u0) (/ total-spent transaction-count) u0))
    )
        (map-set behavior-patterns
            { customer-id: customer-id }
            {
                avg-order-value: avg-order-value,
                purchase-frequency: transaction-count,
                preferred-channels: (list "online" "mobile" "store"),
                seasonal-activity: (list u25 u30 u25 u20),
                discount-sensitivity: u50,
                brand-loyalty: u75,
                churn-risk: (if (> avg-order-value u1000) u10 u30),
                next-purchase-prediction: (+ stacks-block-height u1000)
            }
        )
    )
)

