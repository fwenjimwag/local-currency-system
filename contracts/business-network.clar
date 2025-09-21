;; Local Currency System - Business Network Contract
;; Network of local businesses accepting community currency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-not-found (err u601))
(define-constant err-already-exists (err u602))
(define-constant err-unauthorized (err u603))
(define-constant err-invalid-amount (err u604))
(define-constant err-insufficient-funds (err u605))
(define-constant err-business-inactive (err u606))
(define-constant err-invalid-input (err u607))
(define-constant err-payment-failed (err u608))

;; Business network parameters
(define-constant min-deposit-amount u10000000) ;; 10 LCOIN minimum deposit
(define-constant max-discount-rate u200000) ;; 20% max discount (20/100 * 1000000)
(define-constant loyalty-reward-rate u50000) ;; 5% loyalty reward
(define-constant verification-fee u1000000) ;; 1 LCOIN verification fee

;; Data Variables
(define-data-var next-business-id uint u1)
(define-data-var next-transaction-id uint u1)
(define-data-var next-loyalty-id uint u1)
(define-data-var total-network-volume uint u0)
(define-data-var network-fees-collected uint u0)

;; Business Registry
(define-map businesses
  { business-id: uint }
  {
    owner: principal,
    business-name: (string-ascii 100),
    business-type: (string-ascii 50), ;; "restaurant", "retail", "service", "professional"
    description: (string-ascii 300),
    address: (string-ascii 200),
    contact-info: (string-ascii 100),
    website: (optional (string-ascii 100)),
    registration-date: uint,
    verified: bool,
    verification-date: (optional uint),
    active: bool,
    deposit-amount: uint,
    currency-balance: uint,
    total-transactions: uint,
    total-volume: uint,
    discount-rate: uint, ;; Percentage * 1000000
    loyalty-program: bool,
    reputation-score: uint
  }
)

;; Business owner mapping
(define-map business-owners
  { owner: principal }
  { business-id: uint }
)

;; Payment transactions
(define-map payment-transactions
  { transaction-id: uint }
  {
    business-id: uint,
    customer: principal,
    amount: uint,
    currency-amount: uint,
    stx-amount: (optional uint),
    payment-method: (string-ascii 20), ;; "full-currency", "mixed", "stx-only"
    discount-applied: uint,
    loyalty-earned: uint,
    transaction-date: uint,
    status: (string-ascii 20), ;; "pending", "completed", "refunded", "failed"
    description: (string-ascii 200),
    receipt-hash: (optional (buff 32))
  }
)

;; Customer loyalty accounts
(define-map customer-loyalty
  { customer: principal, business-id: uint }
  {
    total-spent: uint,
    loyalty-points: uint,
    visit-count: uint,
    last-visit: uint,
    tier-level: uint, ;; 1-5 loyalty tiers
    special-offers: (list 5 (string-ascii 100)),
    active: bool
  }
)

;; Business promotions
(define-map business-promotions
  { business-id: uint, promotion-id: uint }
  {
    promotion-type: (string-ascii 30), ;; "discount", "loyalty-bonus", "cashback"
    description: (string-ascii 200),
    discount-rate: uint,
    min-purchase: uint,
    max-uses: uint,
    current-uses: uint,
    start-date: uint,
    end-date: uint,
    active: bool,
    terms: (optional (string-ascii 300))
  }
)

;; Network statistics
(define-map daily-stats
  { date: uint } ;; Date in days since epoch
  {
    total-transactions: uint,
    total-volume: uint,
    active-businesses: uint,
    new-customers: uint,
    currency-circulated: uint,
    average-transaction: uint
  }
)

;; Business ratings and reviews
(define-map business-reviews
  { business-id: uint, reviewer: principal }
  {
    rating: uint, ;; 1-5 stars
    review-text: (optional (string-ascii 500)),
    transaction-id: (optional uint),
    review-date: uint,
    helpful-votes: uint,
    verified-purchase: bool
  }
)

;; Data variables for IDs
(define-data-var next-promotion-id uint u1)
(define-data-var next-review-id uint u1)

;; Public Functions

;; Register business in network
(define-public (register-business
    (business-name (string-ascii 100))
    (business-type (string-ascii 50))
    (description (string-ascii 300))
    (address (string-ascii 200))
    (contact-info (string-ascii 100))
    (deposit-amount uint)
    (discount-rate uint))
  (let
    (
      (business-id (var-get next-business-id))
      (current-time u1640995200)
    )
    (asserts! (is-none (map-get? business-owners {owner: tx-sender})) err-already-exists)
    (asserts! (>= deposit-amount min-deposit-amount) err-invalid-amount)
    (asserts! (<= discount-rate max-discount-rate) err-invalid-input)
    
    ;; Validate business type
    (asserts! (or (is-eq business-type "restaurant")
                  (or (is-eq business-type "retail")
                      (or (is-eq business-type "service")
                          (is-eq business-type "professional")))) err-invalid-input)
    
    ;; Register business
    (map-set businesses
      {business-id: business-id}
      {
        owner: tx-sender,
        business-name: business-name,
        business-type: business-type,
        description: description,
        address: address,
        contact-info: contact-info,
        website: none,
        registration-date: current-time,
        verified: false, ;; Requires verification
        verification-date: none,
        active: true,
        deposit-amount: deposit-amount,
        currency-balance: deposit-amount,
        total-transactions: u0,
        total-volume: u0,
        discount-rate: discount-rate,
        loyalty-program: false,
        reputation-score: u5 ;; Start with 5/10
      }
    )
    
    ;; Map owner to business
    (map-set business-owners
      {owner: tx-sender}
      {business-id: business-id}
    )
    
    ;; Increment business ID
    (var-set next-business-id (+ business-id u1))
    
    (ok business-id)
  )
)

;; Process payment transaction
(define-public (process-payment
    (business-id uint)
    (amount uint)
    (currency-amount uint)
    (description (string-ascii 200)))
  (let
    (
      (transaction-id (var-get next-transaction-id))
      (current-time u1640995200)
      (business (unwrap! (map-get? businesses {business-id: business-id}) err-not-found))
      (discount (/ (* amount (get discount-rate business)) u1000000))
      (final-amount (- amount discount))
      (loyalty-earned (/ (* currency-amount loyalty-reward-rate) u1000000))
    )
    (asserts! (get active business) err-business-inactive)
    (asserts! (get verified business) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= currency-amount amount) err-invalid-amount)
    
    ;; Create transaction record
    (map-set payment-transactions
      {transaction-id: transaction-id}
      {
        business-id: business-id,
        customer: tx-sender,
        amount: amount,
        currency-amount: currency-amount,
        stx-amount: (if (> (- amount currency-amount) u0) (some (- amount currency-amount)) none),
        payment-method: (if (is-eq currency-amount amount) "full-currency" "mixed"),
        discount-applied: discount,
        loyalty-earned: loyalty-earned,
        transaction-date: current-time,
        status: "completed",
        description: description,
        receipt-hash: none
      }
    )
    
    ;; Update business statistics
    (map-set businesses
      {business-id: business-id}
      (merge business {
        total-transactions: (+ (get total-transactions business) u1),
        total-volume: (+ (get total-volume business) final-amount),
        currency-balance: (+ (get currency-balance business) currency-amount)
      })
    )
    
    ;; Update customer loyalty
    (unwrap-panic (update-customer-loyalty tx-sender business-id currency-amount loyalty-earned))
    
    ;; Update network statistics
    (var-set total-network-volume (+ (var-get total-network-volume) final-amount))
    (var-set next-transaction-id (+ transaction-id u1))
    
    (ok transaction-id)
  )
)

;; Enable loyalty program
(define-public (enable-loyalty-program (business-id uint))
  (let
    (
      (business (unwrap! (map-get? businesses {business-id: business-id}) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-unauthorized)
    (asserts! (get active business) err-business-inactive)
    
    ;; Enable loyalty program
    (map-set businesses
      {business-id: business-id}
      (merge business {loyalty-program: true})
    )
    
    (ok true)
  )
)

;; Create business promotion
(define-public (create-promotion
    (business-id uint)
    (promotion-type (string-ascii 30))
    (description (string-ascii 200))
    (discount-rate uint)
    (min-purchase uint)
    (max-uses uint)
    (duration-days uint))
  (let
    (
      (promotion-id (var-get next-promotion-id))
      (current-time u1640995200)
      (business (unwrap! (map-get? businesses {business-id: business-id}) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-unauthorized)
    (asserts! (get active business) err-business-inactive)
    (asserts! (<= discount-rate max-discount-rate) err-invalid-input)
    
    ;; Create promotion
    (map-set business-promotions
      {business-id: business-id, promotion-id: promotion-id}
      {
        promotion-type: promotion-type,
        description: description,
        discount-rate: discount-rate,
        min-purchase: min-purchase,
        max-uses: max-uses,
        current-uses: u0,
        start-date: current-time,
        end-date: (+ current-time (* duration-days u86400)),
        active: true,
        terms: none
      }
    )
    
    (var-set next-promotion-id (+ promotion-id u1))
    (ok promotion-id)
  )
)

;; Submit business review
(define-public (submit-review
    (business-id uint)
    (rating uint)
    (review-text (optional (string-ascii 500)))
    (transaction-id (optional uint)))
  (let
    (
      (current-time u1640995200)
      (business (unwrap! (map-get? businesses {business-id: business-id}) err-not-found))
      (existing-review (map-get? business-reviews {business-id: business-id, reviewer: tx-sender}))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-input)
    (asserts! (get active business) err-business-inactive)
    (asserts! (is-none existing-review) err-already-exists)
    
    ;; Submit review
    (map-set business-reviews
      {business-id: business-id, reviewer: tx-sender}
      {
        rating: rating,
        review-text: review-text,
        transaction-id: transaction-id,
        review-date: current-time,
        helpful-votes: u0,
        verified-purchase: (is-some transaction-id)
      }
    )
    
    ;; Update business reputation (simplified average)
    (let
      (
        (current-score (get reputation-score business))
        (new-score (/ (+ current-score rating) u2)) ;; Simplified averaging
      )
      (map-set businesses
        {business-id: business-id}
        (merge business {reputation-score: new-score})
      )
    )
    
    (ok true)
  )
)

;; Withdraw currency earnings
(define-public (withdraw-earnings (business-id uint) (amount uint))
  (let
    (
      (business (unwrap! (map-get? businesses {business-id: business-id}) err-not-found))
      (available-balance (- (get currency-balance business) (get deposit-amount business)))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= amount available-balance) err-insufficient-funds)
    
    ;; Update business balance
    (map-set businesses
      {business-id: business-id}
      (merge business {
        currency-balance: (- (get currency-balance business) amount)
      })
    )
    
    ;; Transfer would happen here in full implementation
    (ok amount)
  )
)

;; Private Helper Functions

(define-private (update-customer-loyalty (customer principal) (business-id uint) (spent-amount uint) (loyalty-earned uint))
  (let
    (
      (current-time u1640995200)
      (existing-loyalty (map-get? customer-loyalty {customer: customer, business-id: business-id}))
    )
    (match existing-loyalty
      loyalty-record
      ;; Update existing loyalty
      (let
        (
          (new-total-spent (+ (get total-spent loyalty-record) spent-amount))
          (new-points (+ (get loyalty-points loyalty-record) loyalty-earned))
          (new-tier (calculate-tier new-total-spent))
        )
        (map-set customer-loyalty
          {customer: customer, business-id: business-id}
          (merge loyalty-record {
            total-spent: new-total-spent,
            loyalty-points: new-points,
            visit-count: (+ (get visit-count loyalty-record) u1),
            last-visit: current-time,
            tier-level: new-tier
          })
        )
      )
      ;; Create new loyalty record
      (map-set customer-loyalty
        {customer: customer, business-id: business-id}
        {
          total-spent: spent-amount,
          loyalty-points: loyalty-earned,
          visit-count: u1,
          last-visit: current-time,
          tier-level: u1,
          special-offers: (list),
          active: true
        }
      )
    )
    (ok true)
  )
)

(define-private (calculate-tier (total-spent uint))
  (if (>= total-spent u100000000) u5      ;; 100+ LCOIN = Tier 5
      (if (>= total-spent u50000000) u4   ;; 50+ LCOIN = Tier 4  
          (if (>= total-spent u20000000) u3 ;; 20+ LCOIN = Tier 3
              (if (>= total-spent u5000000) u2 u1) ;; 5+ LCOIN = Tier 2, else Tier 1
          )
      )
  )
)

;; Read-only Functions

(define-read-only (get-business (business-id uint))
  (map-get? businesses {business-id: business-id})
)

(define-read-only (get-business-by-owner (owner principal))
  (match (map-get? business-owners {owner: owner})
    business-ref (map-get? businesses {business-id: (get business-id business-ref)})
    none
  )
)

(define-read-only (get-transaction (transaction-id uint))
  (map-get? payment-transactions {transaction-id: transaction-id})
)

(define-read-only (get-customer-loyalty (customer principal) (business-id uint))
  (map-get? customer-loyalty {customer: customer, business-id: business-id})
)

(define-read-only (get-business-review (business-id uint) (reviewer principal))
  (map-get? business-reviews {business-id: business-id, reviewer: reviewer})
)

(define-read-only (get-network-stats)
  {
    total-businesses: (- (var-get next-business-id) u1),
    total-transactions: (- (var-get next-transaction-id) u1),
    total-volume: (var-get total-network-volume),
    fees-collected: (var-get network-fees-collected)
  }
)
