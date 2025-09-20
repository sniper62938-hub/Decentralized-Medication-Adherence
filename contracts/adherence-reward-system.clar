;; adherence-reward-system
;; Token-based rewards for medication compliance with healthcare outcome tracking
;; This contract manages incentive tokens, provider rewards, and outcome measurements

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-USER-NOT-FOUND (err u404))
(define-constant ERR-PROVIDER-NOT-VERIFIED (err u403))
(define-constant ERR-REWARD-ALREADY-CLAIMED (err u409))
(define-constant ERR-MILESTONE-NOT-ACHIEVED (err u410))

;; Token economics constants
(define-constant BASE-REWARD-RATE u100) ;; Base tokens per adherence point
(define-constant PERFECT-ADHERENCE-BONUS u500) ;; Bonus for 100% adherence
(define-constant PROVIDER-REWARD-MULTIPLIER u50) ;; Tokens providers earn per patient improvement
(define-constant MIN-ADHERENCE-FOR-REWARD u70) ;; Minimum adherence % for rewards
(define-constant MAX-DAILY-REWARD u1000) ;; Maximum tokens per day
(define-constant STREAK-BONUS-RATE u10) ;; Additional tokens per consecutive adherent day

;; Token supply and distribution
(define-data-var total-token-supply uint u1000000000) ;; 1 billion tokens
(define-data-var circulating-supply uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var contract-reserve uint u1000000000)

;; User token balances and rewards
(define-map token-balances
  { user: principal }
  { balance: uint })

;; Healthcare provider registry and verification
(define-map verified-providers
  { provider: principal }
  {
    name: (string-utf8 100),
    specialty: (string-utf8 50),
    license-number: (string-ascii 20),
    verified-at: uint,
    is-active: bool,
    total-patients: uint,
    performance-score: uint
  })

;; Patient reward profiles and history
(define-map patient-rewards
  { patient: principal }
  {
    total-earned: uint,
    total-redeemed: uint,
    current-streak: uint,
    best-streak: uint,
    last-reward-date: uint,
    milestone-level: uint,
    provider: (optional principal)
  })

;; Adherence milestones and achievements
(define-map adherence-milestones
  { patient: principal, milestone-id: uint }
  {
    milestone-type: (string-ascii 30), ;; "weekly", "monthly", "streak", "improvement"
    target-value: uint,
    achieved-value: uint,
    reward-amount: uint,
    achieved-date: (optional uint),
    claimed: bool
  })

;; Provider patient outcome tracking
(define-map patient-outcomes
  { provider: principal, patient: principal, period: uint }
  {
    baseline-health-score: uint, ;; 0-100
    current-health-score: uint,  ;; 0-100
    adherence-improvement: int,  ;; Can be negative
    health-improvement: int,     ;; Can be negative
    provider-reward-earned: uint,
    outcome-verified: bool
  })

;; Reward transaction history
(define-map reward-transactions
  { transaction-id: uint }
  {
    recipient: principal,
    amount: uint,
    reward-type: (string-ascii 20), ;; "adherence", "milestone", "provider", "bonus"
    timestamp: uint,
    description: (string-utf8 100)
  })

;; System tracking variables
(define-data-var next-transaction-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var total-users uint u0)
(define-data-var total-providers uint u0)

;; Private helper functions

(define-private (is-verified-provider (provider principal))
  (match (map-get? verified-providers { provider: provider })
    provider-data (get is-active provider-data)
    false))

(define-private (calculate-streak-bonus (streak uint))
  (if (> streak u0)
    (* streak STREAK-BONUS-RATE)
    u0))

(define-private (calculate-adherence-reward (adherence-score uint) (streak uint))
  (if (>= adherence-score MIN-ADHERENCE-FOR-REWARD)
    (let ((base-reward (* adherence-score BASE-REWARD-RATE))
          (streak-bonus (calculate-streak-bonus streak))
          (perfect-bonus (if (is-eq adherence-score u100) 
                           PERFECT-ADHERENCE-BONUS 
                           u0)))
      (if (<= (+ base-reward streak-bonus perfect-bonus) MAX-DAILY-REWARD)
        (+ base-reward streak-bonus perfect-bonus)
        MAX-DAILY-REWARD))
    u0))

(define-private (update-circulating-supply (amount uint) (is-mint bool))
  (if is-mint
    (var-set circulating-supply (+ (var-get circulating-supply) amount))
    (var-set circulating-supply (- (var-get circulating-supply) amount))))

(define-private (mint-tokens (recipient principal) (amount uint))
  (if (<= amount (var-get contract-reserve))
    (begin
      (var-set contract-reserve (- (var-get contract-reserve) amount))
      (update-circulating-supply amount true)
      (match (map-get? token-balances { user: recipient })
        existing-balance (map-set token-balances 
                           { user: recipient } 
                           { balance: (+ (get balance existing-balance) amount) })
        (map-set token-balances { user: recipient } { balance: amount }))
      (ok amount))
    (err ERR-INSUFFICIENT-BALANCE)))

(define-private (record-transaction 
  (recipient principal) 
  (amount uint) 
  (reward-type (string-ascii 20)) 
  (description (string-utf8 100)))
  (let ((transaction-id (var-get next-transaction-id)))
    (map-set reward-transactions 
      { transaction-id: transaction-id }
      {
        recipient: recipient,
        amount: amount,
        reward-type: reward-type,
        timestamp: stacks-block-height,
        description: description
      })
    (var-set next-transaction-id (+ transaction-id u1))
    transaction-id))

;; Public functions for provider management

(define-public (register-provider 
  (name (string-utf8 100)) 
  (specialty (string-utf8 50)) 
  (license-number (string-ascii 20)))
  (begin
    (map-set verified-providers 
      { provider: tx-sender }
      {
        name: name,
        specialty: specialty,
        license-number: license-number,
        verified-at: stacks-block-height,
        is-active: true,
        total-patients: u0,
        performance-score: u100
      })
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok true)))

(define-public (deactivate-provider (provider principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (match (map-get? verified-providers { provider: provider })
      provider-data (map-set verified-providers 
                       { provider: provider } 
                       (merge provider-data { is-active: false }))
      false)
    (ok true)))

;; Patient reward functions

(define-public (initialize-patient-rewards (provider-principal (optional principal)))
  (begin
    (map-set patient-rewards 
      { patient: tx-sender }
      {
        total-earned: u0,
        total-redeemed: u0,
        current-streak: u0,
        best-streak: u0,
        last-reward-date: u0,
        milestone-level: u1,
        provider: provider-principal
      })
    (var-set total-users (+ (var-get total-users) u1))
    (ok true)))

(define-public (award-adherence-tokens 
  (patient principal) 
  (adherence-score uint) 
  (health-improvement int))
  (begin
    ;; Only contract owner or verified providers can award tokens
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) 
                  (is-verified-provider tx-sender)) ERR-UNAUTHORIZED)
    (asserts! (<= adherence-score u100) ERR-INVALID-AMOUNT)
    
    (let ((patient-data (unwrap! (map-get? patient-rewards { patient: patient }) ERR-USER-NOT-FOUND))
          (current-streak (get current-streak patient-data))
          (new-streak (if (>= adherence-score MIN-ADHERENCE-FOR-REWARD) 
                        (+ current-streak u1) 
                        u0))
          (reward-amount (calculate-adherence-reward adherence-score new-streak))
          (transaction-id (record-transaction patient reward-amount "adherence" u"Daily adherence reward")))
      
      ;; Update patient reward data
      (map-set patient-rewards 
        { patient: patient }
        (merge patient-data {
          total-earned: (+ (get total-earned patient-data) reward-amount),
          current-streak: new-streak,
          best-streak: (if (> new-streak (get best-streak patient-data)) 
                         new-streak 
                         (get best-streak patient-data)),
          last-reward-date: stacks-block-height
        }))
      
      ;; Mint and distribute tokens
      (unwrap! (mint-tokens patient reward-amount) ERR-INSUFFICIENT-BALANCE)
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
      
      ;; Award provider tokens if applicable
      (match (get provider patient-data)
        provider-addr (unwrap-panic (award-provider-tokens provider-addr patient health-improvement))
        u0)
      
      (ok reward-amount))))

(define-public (create-milestone 
  (patient principal) 
  (milestone-type (string-ascii 30)) 
  (target-value uint) 
  (reward-amount uint))
  (begin
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) 
                  (is-verified-provider tx-sender)) ERR-UNAUTHORIZED)
    
    (let ((milestone-id (var-get next-milestone-id)))
      (map-set adherence-milestones 
        { patient: patient, milestone-id: milestone-id }
        {
          milestone-type: milestone-type,
          target-value: target-value,
          achieved-value: u0,
          reward-amount: reward-amount,
          achieved-date: none,
          claimed: false
        })
      (var-set next-milestone-id (+ milestone-id u1))
      (ok milestone-id))))

(define-public (claim-milestone-reward (milestone-id uint))
  (let ((milestone-data (unwrap! (map-get? adherence-milestones 
                                   { patient: tx-sender, milestone-id: milestone-id }) 
                                  ERR-USER-NOT-FOUND)))
    (asserts! (not (get claimed milestone-data)) ERR-REWARD-ALREADY-CLAIMED)
    (asserts! (is-some (get achieved-date milestone-data)) ERR-MILESTONE-NOT-ACHIEVED)
    
    (let ((reward-amount (get reward-amount milestone-data))
          (transaction-id (record-transaction tx-sender reward-amount "milestone" u"Milestone achievement reward")))
      
      ;; Mark milestone as claimed
      (map-set adherence-milestones 
        { patient: tx-sender, milestone-id: milestone-id }
        (merge milestone-data { claimed: true }))
      
      ;; Mint and distribute reward
      (unwrap! (mint-tokens tx-sender reward-amount) ERR-INSUFFICIENT-BALANCE)
      
      ;; Update patient total earned
      (match (map-get? patient-rewards { patient: tx-sender })
        patient-data (map-set patient-rewards 
                       { patient: tx-sender } 
                       (merge patient-data { 
                         total-earned: (+ (get total-earned patient-data) reward-amount) 
                       }))
        true)
      
      (ok reward-amount))))

;; Provider reward functions

(define-private (award-provider-tokens 
  (provider principal) 
  (patient principal) 
  (health-improvement int))
  (if (and (> health-improvement 0) (is-verified-provider provider))
    (let ((provider-reward (* (to-uint health-improvement) PROVIDER-REWARD-MULTIPLIER))
          (transaction-id (record-transaction provider provider-reward "provider" u"Patient health improvement reward")))
      
      ;; Mint tokens for provider
      (match (mint-tokens provider provider-reward)
        success (begin
                  ;; Update provider performance tracking
                  (match (map-get? verified-providers { provider: provider })
                    provider-data (map-set verified-providers 
                                     { provider: provider } 
                                     (merge provider-data { 
                                       performance-score: (if (<= (+ (get performance-score provider-data) u5) u100)
                                                            (+ (get performance-score provider-data) u5)
                                                            u100)
                                     }))
                    true)
                  (ok provider-reward))
        error error))
    (ok u0)))

;; Token transfer and redemption functions

(define-public (transfer-tokens (recipient principal) (amount uint))
  (let ((sender-balance (unwrap! (map-get? token-balances { user: tx-sender }) ERR-INSUFFICIENT-BALANCE)))
    (asserts! (>= (get balance sender-balance) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Deduct from sender
    (map-set token-balances 
      { user: tx-sender } 
      { balance: (- (get balance sender-balance) amount) })
    
    ;; Add to recipient
    (match (map-get? token-balances { user: recipient })
      recipient-balance (map-set token-balances 
                          { user: recipient } 
                          { balance: (+ (get balance recipient-balance) amount) })
      (map-set token-balances { user: recipient } { balance: amount }))
    
    (ok amount)))

(define-public (redeem-tokens-for-benefits (amount uint) (benefit-type (string-ascii 20)))
  (let ((user-balance (unwrap! (map-get? token-balances { user: tx-sender }) ERR-INSUFFICIENT-BALANCE)))
    (asserts! (>= (get balance user-balance) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Burn tokens (remove from circulation)
    (map-set token-balances 
      { user: tx-sender } 
      { balance: (- (get balance user-balance) amount) })
    
    (update-circulating-supply amount false)
    
    ;; Record redemption
    (match (map-get? patient-rewards { patient: tx-sender })
      patient-data (map-set patient-rewards 
                     { patient: tx-sender } 
                     (merge patient-data { 
                       total-redeemed: (+ (get total-redeemed patient-data) amount) 
                     }))
      true)
    
    (let ((transaction-id (record-transaction tx-sender amount "redemption" u"Token redemption for benefits")))
      (ok transaction-id))))

;; Read-only functions

(define-read-only (get-token-balance (user principal))
  (default-to { balance: u0 } (map-get? token-balances { user: user })))

(define-read-only (get-patient-reward-data (patient principal))
  (map-get? patient-rewards { patient: patient }))

(define-read-only (get-provider-info (provider principal))
  (map-get? verified-providers { provider: provider }))

(define-read-only (get-milestone-info (patient principal) (milestone-id uint))
  (map-get? adherence-milestones { patient: patient, milestone-id: milestone-id }))

(define-read-only (get-transaction-info (transaction-id uint))
  (map-get? reward-transactions { transaction-id: transaction-id }))

(define-read-only (get-system-stats)
  {
    total-supply: (var-get total-token-supply),
    circulating-supply: (var-get circulating-supply),
    contract-reserve: (var-get contract-reserve),
    total-rewards-distributed: (var-get total-rewards-distributed),
    total-users: (var-get total-users),
    total-providers: (var-get total-providers),
    next-transaction-id: (var-get next-transaction-id)
  })

(define-read-only (calculate-potential-reward (adherence-score uint) (current-streak uint))
  (calculate-adherence-reward adherence-score current-streak))

