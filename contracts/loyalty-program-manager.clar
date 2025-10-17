
;; title: loyalty-program-manager
;; version: 1.0.0
;; summary: Decentralized customer loyalty program management with rewards and tier system
;; description: Manages customer registration, reward points, tier levels, and cross-brand partnerships

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_BALANCE (err u402))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_TIER (err u403))
(define-constant ERR_PARTNERSHIP_NOT_ACTIVE (err u405))

;; Tier thresholds
(define-constant BRONZE_THRESHOLD u0)
(define-constant SILVER_THRESHOLD u1000)
(define-constant GOLD_THRESHOLD u5000)
(define-constant PLATINUM_THRESHOLD u10000)

;; Reward multipliers (basis points, 100 = 1%)
(define-constant BRONZE_MULTIPLIER u100)
(define-constant SILVER_MULTIPLIER u150)
(define-constant GOLD_MULTIPLIER u200)
(define-constant PLATINUM_MULTIPLIER u300)

;; data vars
(define-data-var total-customers uint u0)
(define-data-var total-points-issued uint u0)
(define-data-var program-active bool true)
(define-data-var base-earning-rate uint u10) ;; Base points per dollar spent

;; data maps
(define-map customers
    { customer-id: principal }
    {
        points-balance: uint,
        total-earned: uint,
        total-redeemed: uint,
        tier: (string-ascii 10),
        registration-block: uint,
        last-activity-block: uint,
        is-active: bool
    }
)

(define-map transactions
    { tx-id: uint }
    {
        customer: principal,
        transaction-type: (string-ascii 20),
        points: uint,
        description: (string-ascii 100),
        block-height: uint,
        partner-brand: (optional (string-ascii 50))
    }
)

(define-map brand-partnerships
    { brand-name: (string-ascii 50) }
    {
        is-active: bool,
        point-exchange-rate: uint, ;; Rate for cross-brand point transfers
        partnership-start-block: uint,
        total-points-transferred: uint
    }
)

(define-map reward-redemptions
    { redemption-id: uint }
    {
        customer: principal,
        points-used: uint,
        reward-description: (string-ascii 100),
        redemption-block: uint,
        fulfillment-status: (string-ascii 20)
    }
)

(define-data-var next-tx-id uint u1)
(define-data-var next-redemption-id uint u1)

;; public functions

;; Register a new customer
(define-public (register-customer)
    (let (
        (customer tx-sender)
        (existing-customer (map-get? customers { customer-id: customer }))
    )
        (asserts! (is-none existing-customer) ERR_ALREADY_EXISTS)
        (asserts! (var-get program-active) ERR_UNAUTHORIZED)
        
        (map-set customers
            { customer-id: customer }
            {
                points-balance: u0,
                total-earned: u0,
                total-redeemed: u0,
                tier: "BRONZE",
                registration-block: block-height,
                last-activity-block: block-height,
                is-active: true
            }
        )
        
        (var-set total-customers (+ (var-get total-customers) u1))
        (ok true)
    )
)

;; Award points to customer
(define-public (award-points (customer principal) (points uint) (description (string-ascii 100)))
    (let (
        (customer-data (unwrap! (map-get? customers { customer-id: customer }) ERR_NOT_FOUND))
        (tx-id (var-get next-tx-id))
        (new-balance (+ (get points-balance customer-data) points))
        (new-total-earned (+ (get total-earned customer-data) points))
        (new-tier (calculate-tier new-total-earned))
    )
        (asserts! (> points u0) ERR_INVALID_AMOUNT)
        (asserts! (var-get program-active) ERR_UNAUTHORIZED)
        
        ;; Update customer data
        (map-set customers
            { customer-id: customer }
            (merge customer-data {
                points-balance: new-balance,
                total-earned: new-total-earned,
                tier: new-tier,
                last-activity-block: block-height
            })
        )
        
        ;; Record transaction
        (map-set transactions
            { tx-id: tx-id }
            {
                customer: customer,
                transaction-type: "EARN",
                points: points,
                description: description,
                block-height: block-height,
                partner-brand: none
            }
        )
        
        (var-set next-tx-id (+ tx-id u1))
        (var-set total-points-issued (+ (var-get total-points-issued) points))
        
        (ok tx-id)
    )
)

;; Redeem points for rewards
(define-public (redeem-points (points uint) (reward-description (string-ascii 100)))
    (let (
        (customer tx-sender)
        (customer-data (unwrap! (map-get? customers { customer-id: customer }) ERR_NOT_FOUND))
        (redemption-id (var-get next-redemption-id))
        (tx-id (var-get next-tx-id))
    )
        (asserts! (> points u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (get points-balance customer-data) points) ERR_INSUFFICIENT_BALANCE)
        (asserts! (var-get program-active) ERR_UNAUTHORIZED)
        
        ;; Update customer balance
        (map-set customers
            { customer-id: customer }
            (merge customer-data {
                points-balance: (- (get points-balance customer-data) points),
                total-redeemed: (+ (get total-redeemed customer-data) points),
                last-activity-block: block-height
            })
        )
        
        ;; Record redemption
        (map-set reward-redemptions
            { redemption-id: redemption-id }
            {
                customer: customer,
                points-used: points,
                reward-description: reward-description,
                redemption-block: block-height,
                fulfillment-status: "PENDING"
            }
        )
        
        ;; Record transaction
        (map-set transactions
            { tx-id: tx-id }
            {
                customer: customer,
                transaction-type: "REDEEM",
                points: points,
                description: reward-description,
                block-height: block-height,
                partner-brand: none
            }
        )
        
        (var-set next-redemption-id (+ redemption-id u1))
        (var-set next-tx-id (+ tx-id u1))
        
        (ok redemption-id)
    )
)

;; Transfer points between customers (for gifting)
(define-public (transfer-points (recipient principal) (points uint))
    (let (
        (sender tx-sender)
        (sender-data (unwrap! (map-get? customers { customer-id: sender }) ERR_NOT_FOUND))
        (recipient-data (unwrap! (map-get? customers { customer-id: recipient }) ERR_NOT_FOUND))
        (tx-id (var-get next-tx-id))
    )
        (asserts! (> points u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (get points-balance sender-data) points) ERR_INSUFFICIENT_BALANCE)
        (asserts! (var-get program-active) ERR_UNAUTHORIZED)
        
        ;; Update sender balance
        (map-set customers
            { customer-id: sender }
            (merge sender-data {
                points-balance: (- (get points-balance sender-data) points),
                last-activity-block: block-height
            })
        )
        
        ;; Update recipient balance
        (map-set customers
            { customer-id: recipient }
            (merge recipient-data {
                points-balance: (+ (get points-balance recipient-data) points),
                last-activity-block: block-height
            })
        )
        
        ;; Record transfer transaction
        (map-set transactions
            { tx-id: tx-id }
            {
                customer: sender,
                transaction-type: "TRANSFER_OUT",
                points: points,
                description: "Points transfer to customer",
                block-height: block-height,
                partner-brand: none
            }
        )
        
        (var-set next-tx-id (+ tx-id u1))
        (ok tx-id)
    )
)

;; Add brand partnership
(define-public (add-brand-partnership (brand-name (string-ascii 50)) (exchange-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> exchange-rate u0) ERR_INVALID_AMOUNT)
        
        (map-set brand-partnerships
            { brand-name: brand-name }
            {
                is-active: true,
                point-exchange-rate: exchange-rate,
                partnership-start-block: block-height,
                total-points-transferred: u0
            }
        )
        
        (ok true)
    )
)

;; Cross-brand point transfer
(define-public (cross-brand-transfer (brand-name (string-ascii 50)) (points uint))
    (let (
        (customer tx-sender)
        (customer-data (unwrap! (map-get? customers { customer-id: customer }) ERR_NOT_FOUND))
        (partnership (unwrap! (map-get? brand-partnerships { brand-name: brand-name }) ERR_NOT_FOUND))
        (tx-id (var-get next-tx-id))
        (converted-points (/ (* points (get point-exchange-rate partnership)) u100))
    )
        (asserts! (> points u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (get points-balance customer-data) points) ERR_INSUFFICIENT_BALANCE)
        (asserts! (get is-active partnership) ERR_PARTNERSHIP_NOT_ACTIVE)
        (asserts! (var-get program-active) ERR_UNAUTHORIZED)
        
        ;; Deduct points from customer
        (map-set customers
            { customer-id: customer }
            (merge customer-data {
                points-balance: (- (get points-balance customer-data) points),
                last-activity-block: block-height
            })
        )
        
        ;; Update partnership statistics
        (map-set brand-partnerships
            { brand-name: brand-name }
            (merge partnership {
                total-points-transferred: (+ (get total-points-transferred partnership) points)
            })
        )
        
        ;; Record transaction
        (map-set transactions
            { tx-id: tx-id }
            {
                customer: customer,
                transaction-type: "CROSS_BRAND_TRANSFER",
                points: points,
                description: "Cross-brand point transfer",
                block-height: block-height,
                partner-brand: (some brand-name)
            }
        )
        
        (var-set next-tx-id (+ tx-id u1))
        (ok converted-points)
    )
)

;; Admin function to update program status
(define-public (update-program-status (active bool))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set program-active active)
        (ok true)
    )
)

;; read only functions

;; Get customer information
(define-read-only (get-customer-info (customer principal))
    (map-get? customers { customer-id: customer })
)

;; Get customer points balance
(define-read-only (get-points-balance (customer principal))
    (match (map-get? customers { customer-id: customer })
        customer-data (ok (get points-balance customer-data))
        ERR_NOT_FOUND
    )
)

;; Get customer tier
(define-read-only (get-customer-tier (customer principal))
    (match (map-get? customers { customer-id: customer })
        customer-data (ok (get tier customer-data))
        ERR_NOT_FOUND
    )
)

;; Get transaction details
(define-read-only (get-transaction (tx-id uint))
    (map-get? transactions { tx-id: tx-id })
)

;; Get brand partnership info
(define-read-only (get-brand-partnership (brand-name (string-ascii 50)))
    (map-get? brand-partnerships { brand-name: brand-name })
)

;; Get program statistics
(define-read-only (get-program-stats)
    {
        total-customers: (var-get total-customers),
        total-points-issued: (var-get total-points-issued),
        program-active: (var-get program-active),
        base-earning-rate: (var-get base-earning-rate)
    }
)

;; Get redemption details
(define-read-only (get-redemption (redemption-id uint))
    (map-get? reward-redemptions { redemption-id: redemption-id })
)

;; private functions

;; Calculate customer tier based on total earned points
(define-private (calculate-tier (total-earned uint))
    (if (>= total-earned PLATINUM_THRESHOLD)
        "PLATINUM"
        (if (>= total-earned GOLD_THRESHOLD)
            "GOLD"
            (if (>= total-earned SILVER_THRESHOLD)
                "SILVER"
                "BRONZE"
            )
        )
    )
)

;; Calculate reward multiplier based on tier
(define-private (get-tier-multiplier (tier (string-ascii 10)))
    (if (is-eq tier "PLATINUM")
        PLATINUM_MULTIPLIER
        (if (is-eq tier "GOLD")
            GOLD_MULTIPLIER
            (if (is-eq tier "SILVER")
                SILVER_MULTIPLIER
                BRONZE_MULTIPLIER
            )
        )
    )
)
