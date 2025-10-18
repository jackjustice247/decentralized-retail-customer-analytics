;; Marketing Personalization Engine Contract
;; Personalizes retail marketing campaigns and customer experiences, delivers targeted offers,
;; optimizes campaign timing, tracks engagement metrics, and maximizes marketing effectiveness

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-params (err u202))
(define-constant err-campaign-ended (err u203))
(define-constant err-insufficient-budget (err u204))
(define-constant max-campaign-duration u52560) ;; ~1 year in blocks
(define-constant min-campaign-budget u1000)

;; Data Variables
(define-data-var total-campaigns uint u0)
(define-data-var total-offers uint u0)
(define-data-var platform-engagement-rate uint u0)
(define-data-var personalization-enabled bool true)

;; Campaign Structure
(define-map campaigns
    { campaign-id: uint }
    {
        name: (string-ascii 100),
        budget: uint,
        spent: uint,
        target-segments: (list 5 uint),
        start-block: uint,
        end-block: uint,
        campaign-type: (string-ascii 30),
        status: (string-ascii 20),
        owner: principal,
        conversion-target: uint,
        channel-mix: (list 4 uint)
    }
)

;; Personalized Offers
(define-map offers
    { offer-id: uint }
    {
        campaign-id: uint,
        customer-id: uint,
        offer-type: (string-ascii 30),
        discount-percentage: uint,
        discount-amount: uint,
        product-categories: (list 5 uint),
        valid-until: uint,
        delivery-channel: (string-ascii 20),
        personalization-score: uint,
        created-at: uint
    }
)

;; Campaign Performance Metrics
(define-map campaign-metrics
    { campaign-id: uint }
    {
        impressions: uint,
        clicks: uint,
        conversions: uint,
        revenue: uint,
        engagement-rate: uint,
        conversion-rate: uint,
        roi: uint,
        cost-per-acquisition: uint,
        channel-performance: (list 4 uint)
    }
)

;; Customer Engagement History
(define-map customer-engagement
    { customer-id: uint, campaign-id: uint }
    {
        impressions: uint,
        clicks: uint,
        conversions: uint,
        engagement-score: uint,
        last-interaction: uint,
        preferred-time: uint,
        response-history: (list 10 bool)
    }
)

;; A/B Test Variants
(define-map ab-tests
    { test-id: uint }
    {
        campaign-id: uint,
        variant-a-performance: uint,
        variant-b-performance: uint,
        traffic-split: uint,
        test-duration: uint,
        winning-variant: (string-ascii 10),
        confidence-level: uint
    }
)

;; Marketing Automation Rules
(define-map automation-rules
    { rule-id: uint }
    {
        trigger-event: (string-ascii 50),
        target-segments: (list 3 uint),
        action-type: (string-ascii 30),
        offer-template: uint,
        delay-blocks: uint,
        active: bool,
        execution-count: uint
    }
)

;; Public Functions

;; Create marketing campaign
(define-public (create-campaign (campaign-id uint) (name (string-ascii 100)) (budget uint) (target-segments (list 5 uint)) (duration uint) (campaign-type (string-ascii 30)))
    (let (
        (current-block stacks-block-height)
        (end-block (+ current-block duration))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= budget min-campaign-budget) err-invalid-params)
        (asserts! (<= duration max-campaign-duration) err-invalid-params)
        (asserts! (is-none (map-get? campaigns { campaign-id: campaign-id })) (err u205))
        
        (map-set campaigns
            { campaign-id: campaign-id }
            {
                name: name,
                budget: budget,
                spent: u0,
                target-segments: target-segments,
                start-block: current-block,
                end-block: end-block,
                campaign-type: campaign-type,
                status: "active",
                owner: tx-sender,
                conversion-target: (/ budget u100), ;; 1% conversion target
                channel-mix: (list u25 u25 u25 u25)
            }
        )
        
        ;; Initialize campaign metrics
        (map-set campaign-metrics
            { campaign-id: campaign-id }
            {
                impressions: u0,
                clicks: u0,
                conversions: u0,
                revenue: u0,
                engagement-rate: u0,
                conversion-rate: u0,
                roi: u0,
                cost-per-acquisition: u0,
                channel-performance: (list u0 u0 u0 u0)
            }
        )
        
        (var-set total-campaigns (+ (var-get total-campaigns) u1))
        (ok true)
    )
)

;; Create personalized offer
(define-public (create-personalized-offer (offer-id uint) (campaign-id uint) (customer-id uint) (offer-type (string-ascii 30)) (discount-percentage uint) (product-categories (list 5 uint)) (channel (string-ascii 20)))
    (let (
        (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
        (current-block stacks-block-height)
        (valid-until (+ current-block u1440)) ;; Valid for ~1 week
        (personalization-score (calculate-personalization-score customer-id product-categories))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< current-block (get end-block campaign)) err-campaign-ended)
        (asserts! (<= discount-percentage u100) err-invalid-params)
        
        (map-set offers
            { offer-id: offer-id }
            {
                campaign-id: campaign-id,
                customer-id: customer-id,
                offer-type: offer-type,
                discount-percentage: discount-percentage,
                discount-amount: u0,
                product-categories: product-categories,
                valid-until: valid-until,
                delivery-channel: channel,
                personalization-score: personalization-score,
                created-at: current-block
            }
        )
        
        (var-set total-offers (+ (var-get total-offers) u1))
        (ok true)
    )
)

;; Track customer engagement
(define-public (track-engagement (customer-id uint) (campaign-id uint) (interaction-type (string-ascii 20)) (conversion-value uint))
    (let (
        (existing-engagement (default-to
            {
                impressions: u0,
                clicks: u0,
                conversions: u0,
                engagement-score: u0,
                last-interaction: u0,
                preferred-time: u0,
                response-history: (list)
            }
            (map-get? customer-engagement { customer-id: customer-id, campaign-id: campaign-id })
        ))
        (current-block stacks-block-height)
        (campaign-metrics-data (unwrap! (map-get? campaign-metrics { campaign-id: campaign-id }) err-not-found))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Update customer engagement based on interaction type
        (if (is-eq interaction-type "impression")
            (map-set customer-engagement
                { customer-id: customer-id, campaign-id: campaign-id }
                (merge existing-engagement {
                    impressions: (+ (get impressions existing-engagement) u1),
                    last-interaction: current-block
                })
            )
            (if (is-eq interaction-type "click")
                (map-set customer-engagement
                    { customer-id: customer-id, campaign-id: campaign-id }
                    (merge existing-engagement {
                        clicks: (+ (get clicks existing-engagement) u1),
                        engagement-score: (+ (get engagement-score existing-engagement) u10),
                        last-interaction: current-block
                    })
                )
                (if (is-eq interaction-type "conversion")
                    (map-set customer-engagement
                        { customer-id: customer-id, campaign-id: campaign-id }
                        (merge existing-engagement {
                            conversions: (+ (get conversions existing-engagement) u1),
                            engagement-score: (+ (get engagement-score existing-engagement) u100),
                            last-interaction: current-block
                        })
                    )
                    false
                )
            )
        )
        
        ;; Update campaign metrics
        (update-campaign-metrics campaign-id interaction-type conversion-value)
        (ok true)
    )
)

;; Create automation rule
(define-public (create-automation-rule (rule-id uint) (trigger-event (string-ascii 50)) (target-segments (list 3 uint)) (action-type (string-ascii 30)) (delay-blocks uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set automation-rules
            { rule-id: rule-id }
            {
                trigger-event: trigger-event,
                target-segments: target-segments,
                action-type: action-type,
                offer-template: u0,
                delay-blocks: delay-blocks,
                active: true,
                execution-count: u0
            }
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get campaign details
(define-read-only (get-campaign (campaign-id uint))
    (map-get? campaigns { campaign-id: campaign-id })
)

;; Get campaign performance metrics
(define-read-only (get-campaign-metrics (campaign-id uint))
    (map-get? campaign-metrics { campaign-id: campaign-id })
)

;; Get personalized offer
(define-read-only (get-offer (offer-id uint))
    (map-get? offers { offer-id: offer-id })
)

;; Get customer engagement data
(define-read-only (get-customer-engagement (customer-id uint) (campaign-id uint))
    (map-get? customer-engagement { customer-id: customer-id, campaign-id: campaign-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-campaigns: (var-get total-campaigns),
        total-offers: (var-get total-offers),
        engagement-rate: (var-get platform-engagement-rate),
        personalization-enabled: (var-get personalization-enabled)
    }
)

;; Calculate campaign ROI
(define-read-only (calculate-campaign-roi (campaign-id uint))
    (match (map-get? campaign-metrics { campaign-id: campaign-id })
        metrics (
            match (map-get? campaigns { campaign-id: campaign-id })
                campaign-data (
                    let (
                        (revenue (get revenue metrics))
                        (spent (get spent campaign-data))
                        (roi (if (> spent u0) (/ (* revenue u100) spent) u0))
                    )
                    (some {
                        revenue: revenue,
                        spent: spent,
                        roi: roi,
                        profitable: (> revenue spent)
                    })
                )
                none
        )
        none
    )
)

;; Private Functions

;; Calculate personalization score
(define-private (calculate-personalization-score (customer-id uint) (product-categories (list 5 uint)))
    ;; Simplified scoring based on category match and engagement history
    (let (
        (base-score u50)
        (category-bonus (* (len product-categories) u10))
        (engagement-bonus u20)
    )
        (+ base-score category-bonus engagement-bonus)
    )
)

;; Update campaign metrics
(define-private (update-campaign-metrics (campaign-id uint) (interaction-type (string-ascii 20)) (value uint))
    (let (
        (existing (unwrap-panic (map-get? campaign-metrics { campaign-id: campaign-id })))
    )
        (if (is-eq interaction-type "impression")
            (map-set campaign-metrics
                { campaign-id: campaign-id }
                (merge existing {
                    impressions: (+ (get impressions existing) u1)
                })
            )
            (if (is-eq interaction-type "click")
                (map-set campaign-metrics
                    { campaign-id: campaign-id }
                    (merge existing {
                        clicks: (+ (get clicks existing) u1),
                        engagement-rate: (calculate-engagement-rate 
                            (+ (get clicks existing) u1)
                            (get impressions existing)
                        )
                    })
                )
                (if (is-eq interaction-type "conversion")
                    (map-set campaign-metrics
                        { campaign-id: campaign-id }
                        (merge existing {
                            conversions: (+ (get conversions existing) u1),
                            revenue: (+ (get revenue existing) value),
                            conversion-rate: (calculate-conversion-rate 
                                (+ (get conversions existing) u1)
                                (get clicks existing)
                            )
                        })
                    )
                    false
                )
            )
        )
    )
)

;; Calculate engagement rate
(define-private (calculate-engagement-rate (clicks uint) (impressions uint))
    (if (> impressions u0)
        (/ (* clicks u100) impressions)
        u0
    )
)

;; Calculate conversion rate
(define-private (calculate-conversion-rate (conversions uint) (clicks uint))
    (if (> clicks u0)
        (/ (* conversions u100) clicks)
        u0
    )
)

