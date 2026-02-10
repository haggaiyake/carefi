;; title: CareFi Health Subscription Protocol
;; version: 1.0.0
;; summary: Decentralized health subscription and wellness rewards protocol
;; description: A comprehensive health subscription system with tokenized wellness memberships,
;;              activity tracking, provider network integration, and governance features.

;; ===========================================================================
;; CONSTANTS
;; ===========================================================================

;; Error codes
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVALID_SUBSCRIPTION (err u402))
(define-constant ERR_INSUFFICIENT_BALANCE (err u403))
(define-constant ERR_SUBSCRIPTION_EXPIRED (err u404))
(define-constant ERR_INVALID_TIER (err u405))
(define-constant ERR_ALREADY_EXISTS (err u406))
(define-constant ERR_NOT_FOUND (err u407))
(define-constant ERR_INVALID_AMOUNT (err u408))
(define-constant ERR_INVALID_DURATION (err u409))
(define-constant ERR_PROVIDER_NOT_ACTIVE (err u410))

;; Subscription tiers
(define-constant TIER_BASIC u1)
(define-constant TIER_PREMIUM u2)
(define-constant TIER_ELITE u3)

;; Subscription durations (in blocks, ~10 minutes per block)
(define-constant DURATION_MONTHLY u4320)   ;; ~30 days
(define-constant DURATION_QUARTERLY u12960) ;; ~90 days
(define-constant DURATION_ANNUAL u52560)    ;; ~365 days

;; Subscription fees in STX (microSTX)
(define-constant FEE_BASIC_MONTHLY u10000000)    ;; 10 STX
(define-constant FEE_PREMIUM_MONTHLY u25000000)  ;; 25 STX
(define-constant FEE_ELITE_MONTHLY u50000000)    ;; 50 STX

;; Wellness token multipliers
(define-constant MULTIPLIER_BASIC u1)
(define-constant MULTIPLIER_PREMIUM u2)
(define-constant MULTIPLIER_ELITE u3)

;; Activity types
(define-constant ACTIVITY_EXERCISE u1)
(define-constant ACTIVITY_MEDITATION u2)
(define-constant ACTIVITY_CHECKUP u3)
(define-constant ACTIVITY_VACCINATION u4)
(define-constant ACTIVITY_NUTRITION u5)

;; Governance
(define-constant PROPOSAL_VOTING_PERIOD u2016) ;; ~14 days
(define-constant MIN_PROPOSAL_THRESHOLD u1000000) ;; 1M WELL tokens

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; ===========================================================================
;; DATA VARIABLES
;; ===========================================================================

;; Protocol state
(define-data-var protocol-active bool true)
(define-data-var total-subscribers uint u0)
(define-data-var total-providers uint u0)
(define-data-var wellness-token-supply uint u0)
(define-data-var protocol-treasury uint u0)

;; Governance
(define-data-var proposal-count uint u0)
(define-data-var governance-token-supply uint u1000000000) ;; 1B WELL tokens

;; ===========================================================================
;; DATA MAPS
;; ===========================================================================

;; User subscriptions
(define-map subscriptions
  { user: principal }
  {
    tier: uint,
    start-block: uint,
    end-block: uint,
    auto-renew: bool,
    wellness-tokens: uint,
    total-activities: uint
  }
)

;; Wellness token balances
(define-map wellness-balances
  { user: principal }
  { balance: uint }
)

;; User activity records
(define-map user-activities
  { user: principal, activity-id: uint }
  {
    activity-type: uint,
    timestamp: uint,
    reward-amount: uint,
    verified: bool
  }
)

;; Activity counters per user
(define-map activity-counters
  { user: principal }
  { count: uint }
)

;; Healthcare providers
(define-map providers
  { provider: principal }
  {
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    rating: uint,
    total-patients: uint,
    active: bool,
    registration-block: uint
  }
)

;; Provider services
(define-map provider-services
  { provider: principal, service-id: uint }
  {
    name: (string-ascii 100),
    price: uint,
    duration: uint,
    available: bool
  }
)

;; Service counters per provider
(define-map service-counters
  { provider: principal }
  { count: uint }
)

;; Provider ratings
(define-map provider-ratings
  { provider: principal, rater: principal }
  {
    rating: uint,
    timestamp: uint
  }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool
  }
)

;; Proposal votes
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool,
    voting-power: uint,
    timestamp: uint
  }
)

;; Staking balances
(define-map staked-balances
  { user: principal }
  {
    amount: uint,
    stake-block: uint,
    rewards: uint
  }
)

;; ===========================================================================
;; PRIVATE FUNCTIONS
;; ===========================================================================

;; Calculate subscription fee based on tier and duration
(define-private (calculate-subscription-fee (tier uint) (duration uint))
  (let (
    (monthly-fee (if (is-eq tier TIER_BASIC)
                    FEE_BASIC_MONTHLY
                    (if (is-eq tier TIER_PREMIUM)
                        FEE_PREMIUM_MONTHLY
                        FEE_ELITE_MONTHLY)))
    (duration-multiplier (if (is-eq duration DURATION_MONTHLY)
                           u1
                           (if (is-eq duration DURATION_QUARTERLY)
                               u3
                               u12)))
  )
    (* monthly-fee duration-multiplier)
  )
)

;; Calculate wellness token reward
(define-private (calculate-wellness-reward (user principal) (activity-type uint))
  (let (
    (subscription (unwrap! (map-get? subscriptions { user: user }) u0))
    (tier (get tier subscription))
    (base-reward (if (is-eq activity-type ACTIVITY_EXERCISE)
                   u100
                   (if (is-eq activity-type ACTIVITY_MEDITATION)
                       u50
                       (if (is-eq activity-type ACTIVITY_CHECKUP)
                           u200
                           (if (is-eq activity-type ACTIVITY_VACCINATION)
                               u500
                               u75)))))
    (multiplier (if (is-eq tier TIER_BASIC)
                   MULTIPLIER_BASIC
                   (if (is-eq tier TIER_PREMIUM)
                       MULTIPLIER_PREMIUM
                       MULTIPLIER_ELITE)))
  )
    (* base-reward multiplier)
  )
)

;; Check if subscription is active
(define-private (is-subscription-active (user principal))
  (match (map-get? subscriptions { user: user })
    subscription (>= (get end-block subscription) stacks-block-height)
    false
  )
)

;; Update wellness token balance
(define-private (update-wellness-balance (user principal) (amount uint))
  (let (
    (current-balance (default-to u0 (get balance (map-get? wellness-balances { user: user }))))
    (new-balance (+ current-balance amount))
  )
    (map-set wellness-balances { user: user } { balance: new-balance })
    (var-set wellness-token-supply (+ (var-get wellness-token-supply) amount))
    new-balance
  )
)

;; ===========================================================================
;; PUBLIC FUNCTIONS
;; ===========================================================================

;; Subscribe to health protocol
(define-public (subscribe (tier uint) (duration uint) (auto-renew bool))
  (let (
    (user tx-sender)
    (fee (calculate-subscription-fee tier duration))
    (current-subscription (map-get? subscriptions { user: user }))
  )
    ;; Validate inputs
    (asserts! (var-get protocol-active) ERR_NOT_AUTHORIZED)
    (asserts! (or (is-eq tier TIER_BASIC) (is-eq tier TIER_PREMIUM) (is-eq tier TIER_ELITE)) ERR_INVALID_TIER)
    (asserts! (or (is-eq duration DURATION_MONTHLY) (is-eq duration DURATION_QUARTERLY) (is-eq duration DURATION_ANNUAL)) ERR_INVALID_DURATION)
    (asserts! (> fee u0) ERR_INVALID_AMOUNT)
    
    ;; Check if user already has active subscription
    (asserts! (not (is-subscription-active user)) ERR_ALREADY_EXISTS)
    
    ;; Transfer payment
    (try! (stx-transfer? fee user (as-contract tx-sender)))
    
    ;; Create subscription
    (map-set subscriptions
      { user: user }
      {
        tier: tier,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration),
        auto-renew: auto-renew,
        wellness-tokens: u0,
        total-activities: u0
      }
    )
    
    ;; Initialize wellness balance
    (map-set wellness-balances { user: user } { balance: u0 })
    
    ;; Initialize activity counter
    (map-set activity-counters { user: user } { count: u0 })
    
    ;; Update protocol state
    (var-set total-subscribers (+ (var-get total-subscribers) u1))
    (var-set protocol-treasury (+ (var-get protocol-treasury) fee))
    
    (ok true)
  )
)

;; Record health activity
(define-public (record-activity (activity-type uint))
  (let (
    (user tx-sender)
    (activity-counter (default-to u0 (get count (map-get? activity-counters { user: user }))))
    (activity-id (+ activity-counter u1))
    (reward-amount (calculate-wellness-reward user activity-type))
  )
    ;; Validate subscription
    (asserts! (is-subscription-active user) ERR_SUBSCRIPTION_EXPIRED)
    (asserts! (<= activity-type u5) ERR_INVALID_AMOUNT)
    
    ;; Record activity
    (map-set user-activities
      { user: user, activity-id: activity-id }
      {
        activity-type: activity-type,
        timestamp: stacks-block-height,
        reward-amount: reward-amount,
        verified: true
      }
    )
    
    ;; Update activity counter
    (map-set activity-counters { user: user } { count: activity-id })
    
    ;; Update subscription stats
    (match (map-get? subscriptions { user: user })
      subscription (map-set subscriptions
                     { user: user }
                     (merge subscription {
                       wellness-tokens: (+ (get wellness-tokens subscription) reward-amount),
                       total-activities: (+ (get total-activities subscription) u1)
                     }))
      false
    )
    
    ;; Mint wellness tokens
    (update-wellness-balance user reward-amount)
    
    (ok reward-amount)
  )
)

;; Register healthcare provider
(define-public (register-provider (name (string-ascii 100)) (specialty (string-ascii 50)))
  (let (
    (provider tx-sender)
    (existing-provider (map-get? providers { provider: provider }))
  )
    (asserts! (var-get protocol-active) ERR_NOT_AUTHORIZED)
    (asserts! (is-none existing-provider) ERR_ALREADY_EXISTS)
    
    ;; Register provider
    (map-set providers
      { provider: provider }
      {
        name: name,
        specialty: specialty,
        rating: u50, ;; Start with 5.0 rating (out of 10)
        total-patients: u0,
        active: true,
        registration-block: stacks-block-height
      }
    )
    
    ;; Initialize service counter
    (map-set service-counters { provider: provider } { count: u0 })
    
    ;; Update total providers
    (var-set total-providers (+ (var-get total-providers) u1))
    
    (ok true)
  )
)

;; Add provider service
(define-public (add-service (name (string-ascii 100)) (price uint) (duration uint))
  (let (
    (provider tx-sender)
    (service-counter (default-to u0 (get count (map-get? service-counters { provider: provider }))))
    (service-id (+ service-counter u1))
    (provider-info (unwrap! (map-get? providers { provider: provider }) ERR_NOT_FOUND))
  )
    (asserts! (get active provider-info) ERR_PROVIDER_NOT_ACTIVE)
    (asserts! (> price u0) ERR_INVALID_AMOUNT)
    
    ;; Add service
    (map-set provider-services
      { provider: provider, service-id: service-id }
      {
        name: name,
        price: price,
        duration: duration,
        available: true
      }
    )
    
    ;; Update service counter
    (map-set service-counters { provider: provider } { count: service-id })
    
    (ok service-id)
  )
)

;; Rate healthcare provider
(define-public (rate-provider (provider principal) (rating uint))
  (let (
    (rater tx-sender)
    (provider-info (unwrap! (map-get? providers { provider: provider }) ERR_NOT_FOUND))
  )
    (asserts! (is-subscription-active rater) ERR_SUBSCRIPTION_EXPIRED)
    (asserts! (and (>= rating u1) (<= rating u10)) ERR_INVALID_AMOUNT)
    (asserts! (get active provider-info) ERR_PROVIDER_NOT_ACTIVE)
    
    ;; Record rating
    (map-set provider-ratings
      { provider: provider, rater: rater }
      {
        rating: rating,
        timestamp: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Stake wellness tokens for governance
(define-public (stake-tokens (amount uint))
  (let (
    (user tx-sender)
    (current-balance (default-to u0 (get balance (map-get? wellness-balances { user: user }))))
    (current-stake (default-to u0 (get amount (map-get? staked-balances { user: user }))))
  )
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_BALANCE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    ;; Update balances
    (map-set wellness-balances
      { user: user }
      { balance: (- current-balance amount) }
    )
    
    (map-set staked-balances
      { user: user }
      {
        amount: (+ current-stake amount),
        stake-block: stacks-block-height,
        rewards: u0
      }
    )
    
    (ok true)
  )
)

;; Create governance proposal
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)))
  (let (
    (proposer tx-sender)
    (proposal-id (+ (var-get proposal-count) u1))
    (staked-amount (default-to u0 (get amount (map-get? staked-balances { user: proposer }))))
  )
    (asserts! (>= staked-amount MIN_PROPOSAL_THRESHOLD) ERR_INSUFFICIENT_BALANCE)
    
    ;; Create proposal
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: proposer,
        title: title,
        description: description,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height PROPOSAL_VOTING_PERIOD),
        yes-votes: u0,
        no-votes: u0,
        executed: false
      }
    )
    
    (var-set proposal-count proposal-id)
    
    (ok proposal-id)
  )
)

;; Vote on governance proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let (
    (voter tx-sender)
    (voting-power (default-to u0 (get amount (map-get? staked-balances { user: voter }))))
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_NOT_FOUND))
    (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
  )
    (asserts! (> voting-power u0) ERR_INSUFFICIENT_BALANCE)
    (asserts! (<= stacks-block-height (get end-block proposal)) ERR_SUBSCRIPTION_EXPIRED)
    (asserts! (is-none existing-vote) ERR_ALREADY_EXISTS)
    
    ;; Record vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: voter }
      {
        vote: vote,
        voting-power: voting-power,
        timestamp: stacks-block-height
      }
    )
    
    ;; Update proposal vote counts
    (if vote
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { yes-votes: (+ (get yes-votes proposal) voting-power) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { no-votes: (+ (get no-votes proposal) voting-power) })
      )
    )
    
    (ok true)
  )
)

;; ===========================================================================
;; READ-ONLY FUNCTIONS
;; ===========================================================================

;; Get user subscription details
(define-read-only (get-subscription (user principal))
  (map-get? subscriptions { user: user })
)

;; Get wellness token balance
(define-read-only (get-wellness-balance (user principal))
  (default-to u0 (get balance (map-get? wellness-balances { user: user })))
)

;; Get user activity count
(define-read-only (get-activity-count (user principal))
  (default-to u0 (get count (map-get? activity-counters { user: user })))
)

;; Get user activity details
(define-read-only (get-user-activity (user principal) (activity-id uint))
  (map-get? user-activities { user: user, activity-id: activity-id })
)

;; Get provider details
(define-read-only (get-provider (provider principal))
  (map-get? providers { provider: provider })
)

;; Get provider service details
(define-read-only (get-provider-service (provider principal) (service-id uint))
  (map-get? provider-services { provider: provider, service-id: service-id })
)

;; Get provider service count
(define-read-only (get-service-count (provider principal))
  (default-to u0 (get count (map-get? service-counters { provider: provider })))
)

;; Get staked balance
(define-read-only (get-staked-balance (user principal))
  (map-get? staked-balances { user: user })
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get proposal vote
(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

;; Get protocol statistics
(define-read-only (get-protocol-stats)
  {
    active: (var-get protocol-active),
    total-subscribers: (var-get total-subscribers),
    total-providers: (var-get total-providers),
    wellness-token-supply: (var-get wellness-token-supply),
    protocol-treasury: (var-get protocol-treasury),
    governance-token-supply: (var-get governance-token-supply),
    proposal-count: (var-get proposal-count)
  }
)

;; Check if subscription is active (public version)
(define-read-only (is-subscription-active-public (user principal))
  (is-subscription-active user)
)

;; Calculate subscription fee (public version)
(define-read-only (get-subscription-fee (tier uint) (duration uint))
  (calculate-subscription-fee tier duration)
)

;; Get wellness reward amount for activity
(define-read-only (get-wellness-reward (user principal) (activity-type uint))
  (calculate-wellness-reward user activity-type)
)
