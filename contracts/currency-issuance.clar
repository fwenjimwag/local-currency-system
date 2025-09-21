;; Local Currency System - Currency Issuance Contract
;; Issue and manage local currency backed by community trust

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-not-found (err u501))
(define-constant err-already-exists (err u502))
(define-constant err-unauthorized (err u503))
(define-constant err-invalid-amount (err u504))
(define-constant err-insufficient-funds (err u505))
(define-constant err-mint-limit-exceeded (err u506))
(define-constant err-burn-limit-exceeded (err u507))
(define-constant err-invalid-input (err u508))

;; Currency parameters
(define-constant initial-supply u1000000000000) ;; 1 million tokens with 6 decimals
(define-constant max-supply u10000000000000) ;; 10 million tokens max
(define-constant decimals u6)
(define-constant daily-mint-limit u100000000000) ;; 100k tokens per day
(define-constant min-backing-ratio u750000) ;; 75% backing ratio (75/100 * 1000000)

;; Data Variables
(define-data-var total-supply uint u0)
(define-data-var currency-name (string-ascii 32) "LocalCoin")
(define-data-var currency-symbol (string-ascii 10) "LCOIN")
(define-data-var backing-reserve uint u0)
(define-data-var daily-minted uint u0)
(define-data-var last-mint-day uint u0)
(define-data-var exchange-rate uint u1000000) ;; 1:1 with STX initially
(define-data-var governance-threshold uint u3) ;; Votes needed for governance

;; Token balances
(define-map token-balances
  { owner: principal }
  { balance: uint }
)

;; Allowances for transfers
(define-map allowances
  { owner: principal, spender: principal }
  { allowance: uint }
)

;; Community members and governance
(define-map community-members
  { member: principal }
  {
    join-date: uint,
    voting-power: uint,
    reputation-score: uint,
    active: bool,
    total-contributions: uint,
    governance-participation: uint
  }
)

;; Governance proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    proposal-type: (string-ascii 30), ;; "mint", "burn", "rate-change", "policy"
    description: (string-ascii 500),
    amount: (optional uint),
    new-rate: (optional uint),
    votes-for: uint,
    votes-against: uint,
    status: (string-ascii 20), ;; "active", "passed", "rejected", "executed"
    created-at: uint,
    voting-ends: uint,
    execution-delay: uint
  }
)

;; Voting records
(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint, timestamp: uint }
)

;; Transaction history
(define-map transaction-history
  { tx-id: uint }
  {
    from: (optional principal),
    to: (optional principal),
    amount: uint,
    tx-type: (string-ascii 20), ;; "mint", "burn", "transfer", "backing"
    timestamp: uint,
    block-height: uint,
    memo: (optional (string-ascii 100))
  }
)

;; Backing assets
(define-map backing-assets
  { asset-id: uint }
  {
    asset-type: (string-ascii 30), ;; "stx", "btc", "community-pledge", "business-guarantee"
    amount: uint,
    contributor: principal,
    lock-period: uint,
    unlock-height: uint,
    verified: bool
  }
)

;; Data variables for IDs
(define-data-var next-proposal-id uint u1)
(define-data-var next-tx-id uint u1)
(define-data-var next-asset-id uint u1)

;; Public Functions

;; Register as community member
(define-public (join-community (initial-contribution uint))
  (let
    (
      (current-time u1640995200)
      (existing-member (map-get? community-members {member: tx-sender}))
    )
    (asserts! (is-none existing-member) err-already-exists)
    (asserts! (>= initial-contribution u1000000) err-invalid-amount) ;; Min 1 LCOIN
    
    ;; Register member
    (map-set community-members
      {member: tx-sender}
      {
        join-date: current-time,
        voting-power: u1,
        reputation-score: u100,
        active: true,
        total-contributions: initial-contribution,
        governance-participation: u0
      }
    )
    
    ;; Mint initial tokens if authorized
    (if (>= (var-get backing-reserve) (* initial-contribution u2))
      (begin
        (unwrap-panic (mint-tokens tx-sender initial-contribution "community-join"))
        true
      )
      true
    )
    
    (ok true)
  )
)

;; Mint new currency tokens
(define-public (mint-tokens (recipient principal) (amount uint) (memo (string-ascii 100)))
  (let
    (
      (current-supply (var-get total-supply))
      (current-time u1640995200)
      (today (/ current-time u86400))
      (current-balance (default-to u0 (get balance (map-get? token-balances {owner: recipient}))))
    )
    ;; Check permissions and limits
    (asserts! (or (is-eq tx-sender contract-owner)
                  (is-community-member tx-sender)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= (+ current-supply amount) max-supply) err-mint-limit-exceeded)
    
    ;; Check daily mint limit
    (if (is-eq (var-get last-mint-day) today)
      (asserts! (<= (+ (var-get daily-minted) amount) daily-mint-limit) err-mint-limit-exceeded)
      (begin
        (var-set daily-minted u0)
        (var-set last-mint-day today)
      )
    )
    
    ;; Check backing ratio
    (let
      (
        (new-supply (+ current-supply amount))
        (backing-ratio (if (> new-supply u0) (/ (* (var-get backing-reserve) u1000000) new-supply) u0))
      )
      (asserts! (>= backing-ratio min-backing-ratio) err-insufficient-funds)
      
      ;; Update balances and supply
      (map-set token-balances
        {owner: recipient}
        {balance: (+ current-balance amount)}
      )
      
      (var-set total-supply new-supply)
      (var-set daily-minted (+ (var-get daily-minted) amount))
      
      ;; Record transaction
      (unwrap-panic (record-transaction none (some recipient) amount "mint" (some memo)))
      
      (ok amount)
    )
  )
)

;; Burn currency tokens
(define-public (burn-tokens (amount uint) (memo (string-ascii 100)))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? token-balances {owner: tx-sender}))))
      (current-supply (var-get total-supply))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= current-balance amount) err-insufficient-funds)
    
    ;; Update balance and supply
    (map-set token-balances
      {owner: tx-sender}
      {balance: (- current-balance amount)}
    )
    
    (var-set total-supply (- current-supply amount))
    
    ;; Record transaction
    (unwrap-panic (record-transaction (some tx-sender) none amount "burn" (some memo)))
    
    (ok amount)
  )
)

;; Transfer tokens
(define-public (transfer (recipient principal) (amount uint) (memo (optional (string-ascii 100))))
  (let
    (
      (sender-balance (default-to u0 (get balance (map-get? token-balances {owner: tx-sender}))))
      (recipient-balance (default-to u0 (get balance (map-get? token-balances {owner: recipient}))))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= sender-balance amount) err-insufficient-funds)
    (asserts! (not (is-eq tx-sender recipient)) err-invalid-input)
    
    ;; Update balances
    (map-set token-balances
      {owner: tx-sender}
      {balance: (- sender-balance amount)}
    )
    
    (map-set token-balances
      {owner: recipient}
      {balance: (+ recipient-balance amount)}
    )
    
    ;; Record transaction
    (unwrap-panic (record-transaction (some tx-sender) (some recipient) amount "transfer" memo))
    
    (ok amount)
  )
)

;; Add backing to reserve
(define-public (add-backing (amount uint) (asset-type (string-ascii 30)) (lock-period uint))
  (let
    (
      (asset-id (var-get next-asset-id))
      (current-time u1640995200)
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-community-member tx-sender) err-unauthorized)
    
    ;; Record backing asset
    (map-set backing-assets
      {asset-id: asset-id}
      {
        asset-type: asset-type,
        amount: amount,
        contributor: tx-sender,
        lock-period: lock-period,
        unlock-height: (+ u1000000 lock-period),
        verified: false ;; Requires verification
      }
    )
    
    ;; Update reserve (after verification this would be confirmed)
    (var-set backing-reserve (+ (var-get backing-reserve) amount))
    (var-set next-asset-id (+ asset-id u1))
    
    ;; Record transaction
    (unwrap-panic (record-transaction (some tx-sender) none amount "backing" (some "Asset backing added")))
    
    (ok asset-id)
  )
)

;; Create governance proposal
(define-public (create-proposal 
    (proposal-type (string-ascii 30))
    (description (string-ascii 500))
    (amount (optional uint))
    (new-rate (optional uint)))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (current-time u1640995200)
      (voting-period u604800) ;; 7 days
    )
    (asserts! (is-community-member tx-sender) err-unauthorized)
    
    ;; Create proposal
    (map-set governance-proposals
      {proposal-id: proposal-id}
      {
        proposer: tx-sender,
        proposal-type: proposal-type,
        description: description,
        amount: amount,
        new-rate: new-rate,
        votes-for: u0,
        votes-against: u0,
        status: "active",
        created-at: current-time,
        voting-ends: (+ current-time voting-period),
        execution-delay: u86400 ;; 1 day delay after voting
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) err-not-found))
      (member (unwrap! (map-get? community-members {member: tx-sender}) err-unauthorized))
      (voting-power (get voting-power member))
      (current-time u1640995200)
    )
    (asserts! (is-eq (get status proposal) "active") err-invalid-input)
    (asserts! (< current-time (get voting-ends proposal)) err-invalid-input)
    (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: tx-sender})) err-already-exists)
    
    ;; Record vote
    (map-set votes
      {proposal-id: proposal-id, voter: tx-sender}
      {
        vote: vote-for,
        voting-power: voting-power,
        timestamp: current-time
      }
    )
    
    ;; Update proposal vote counts
    (if vote-for
      (map-set governance-proposals
        {proposal-id: proposal-id}
        (merge proposal {votes-for: (+ (get votes-for proposal) voting-power)})
      )
      (map-set governance-proposals
        {proposal-id: proposal-id}
        (merge proposal {votes-against: (+ (get votes-against proposal) voting-power)})
      )
    )
    
    ;; Update member participation
    (map-set community-members
      {member: tx-sender}
      (merge member {governance-participation: (+ (get governance-participation member) u1)})
    )
    
    (ok true)
  )
)

;; Private Helper Functions

(define-private (is-community-member (user principal))
  (match (map-get? community-members {member: user})
    member (get active member)
    false
  )
)

(define-private (record-transaction (from (optional principal)) (to (optional principal)) (amount uint) (tx-type (string-ascii 20)) (memo (optional (string-ascii 100))))
  (let
    (
      (tx-id (var-get next-tx-id))
      (current-time u1640995200)
    )
    (map-set transaction-history
      {tx-id: tx-id}
      {
        from: from,
        to: to,
        amount: amount,
        tx-type: tx-type,
        timestamp: current-time,
        block-height: u1000000,
        memo: memo
      }
    )
    (var-set next-tx-id (+ tx-id u1))
    (ok tx-id)
  )
)

;; Read-only Functions

(define-read-only (get-balance (owner principal))
  (default-to u0 (get balance (map-get? token-balances {owner: owner})))
)

(define-read-only (get-total-supply)
  (var-get total-supply)
)

(define-read-only (get-currency-info)
  {
    name: (var-get currency-name),
    symbol: (var-get currency-symbol),
    decimals: decimals,
    total-supply: (var-get total-supply),
    max-supply: max-supply,
    backing-reserve: (var-get backing-reserve),
    exchange-rate: (var-get exchange-rate)
  }
)

(define-read-only (get-community-member (member principal))
  (map-get? community-members {member: member})
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals {proposal-id: proposal-id})
)

(define-read-only (get-transaction (tx-id uint))
  (map-get? transaction-history {tx-id: tx-id})
)

(define-read-only (get-backing-ratio)
  (let
    (
      (supply (var-get total-supply))
      (reserve (var-get backing-reserve))
    )
    (if (> supply u0)
      (/ (* reserve u1000000) supply)
      u0
    )
  )
)

