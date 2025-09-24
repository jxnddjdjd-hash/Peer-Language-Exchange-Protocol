;; Teaching Reward System Contract
;; Manages token distribution and incentives for native speakers providing quality language instruction
;; Implements quality scoring mechanisms and community governance features

;; Token Definition
(define-fungible-token peer-lang-token)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-INSUFFICIENT-BALANCE (err u301))
(define-constant ERR-INVALID-AMOUNT (err u302))
(define-constant ERR-SESSION-NOT-FOUND (err u303))
(define-constant ERR-ALREADY-REWARDED (err u304))
(define-constant ERR-INVALID-RATING (err u305))
(define-constant ERR-TEACHER-NOT-FOUND (err u306))
(define-constant ERR-INSUFFICIENT-STAKE (err u307))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u308))
(define-constant ERR-VOTING-CLOSED (err u309))

;; Reward Constants
(define-constant BASE-REWARD-PER-HOUR u100)  ;; Base tokens per teaching hour
(define-constant QUALITY-MULTIPLIER-MAX u200)  ;; Max 2x multiplier for quality
(define-constant MIN-RATING-FOR-REWARD u60)  ;; Minimum rating (out of 100) to earn rewards
(define-constant STAKE-REQUIREMENT u1000)  ;; Minimum tokens to stake for premium features
(define-constant GOVERNANCE-VOTING-PERIOD u144)  ;; Voting period in blocks (~24 hours)

;; Data Variables
(define-data-var total-supply uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var next-proposal-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var reward-pool-balance uint u10000000)  ;; Initial reward pool

;; Teacher Profiles and Performance
(define-map teacher-profiles
  { teacher: principal }
  {
    total-sessions: uint,
    total-hours-taught: uint,
    total-earnings: uint,
    average-rating: uint,
    total-ratings-received: uint,
    reputation-score: uint,
    languages-taught: (list 10 (string-ascii 50)),
    teaching-level: uint,  ;; 1-5 scale (novice to expert)
    is-verified: bool,
    stake-amount: uint,
    last-active: uint,
    withdrawal-pending: uint
  }
)

;; Session Rewards Tracking
(define-map session-rewards
  { session-id: uint }
  {
    teacher: principal,
    learner: principal,
    duration-hours: uint,
    base-reward: uint,
    quality-bonus: uint,
    total-reward: uint,
    learner-rating: uint,
    is-paid: bool,
    payment-date: uint,
    session-date: uint
  }
)

;; Token Staking for Premium Features
(define-map user-stakes
  { staker: principal }
  {
    staked-amount: uint,
    stake-date: uint,
    unlock-height: uint,
    premium-features-active: bool,
    governance-weight: uint
  }
)

;; Quality Scoring System
(define-map quality-metrics
  { teacher: principal, metric-type: (string-ascii 30) }
  {
    score: uint,
    evaluations-count: uint,
    last-updated: uint,
    trend: (string-ascii 10)  ;; "improving", "stable", "declining"
  }
)

;; Community Governance Proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 30),  ;; "parameter-change", "feature-addition", "treasury-allocation"
    voting-start: uint,
    voting-end: uint,
    votes-for: uint,
    votes-against: uint,
    min-votes-required: uint,
    is-executed: bool,
    execution-payload: (optional (string-ascii 200))
  }
)

;; User Votes on Proposals
(define-map user-votes
  { voter: principal, proposal-id: uint }
  {
    vote: bool,  ;; true = for, false = against
    weight: uint,
    vote-date: uint
  }
)

;; Token Balance Tracking
(define-map token-balances principal uint)

;; Reward Distribution History
(define-map reward-history
  { teacher: principal, period: uint }
  {
    sessions-taught: uint,
    total-hours: uint,
    base-rewards: uint,
    quality-bonuses: uint,
    governance-rewards: uint,
    total-earned: uint,
    period-start: uint,
    period-end: uint
  }
)

;; Treasury Operations
(define-map treasury-operations
  { operation-id: uint }
  {
    operation-type: (string-ascii 30),
    amount: uint,
    recipient: (optional principal),
    description: (string-ascii 200),
    executed-by: principal,
    execution-date: uint
  }
)

;; Private Functions

;; Calculate quality bonus based on ratings and performance
(define-private (calculate-quality-bonus (base-reward uint) (teacher-rating uint) (consistency-score uint))
  (let (
    (rating-factor (/ (* teacher-rating u100) u100))  ;; Normalize rating
    (consistency-factor (if (> consistency-score u100) u100 consistency-score))  ;; Cap consistency at 100
    (combined-factor (/ (+ rating-factor consistency-factor) u2))  ;; Average the factors
    (bonus-multiplier (/ (* combined-factor QUALITY-MULTIPLIER-MAX) u100))
  )
    (/ (* base-reward bonus-multiplier) u100)
  )
)

;; Update teacher reputation based on recent performance
(define-private (update-teacher-reputation (teacher principal) (new-rating uint))
  (let (
    (profile-opt (map-get? teacher-profiles { teacher: teacher }))
  )
    (if (is-some profile-opt)
      (let (
        (profile (unwrap-panic profile-opt))
        (current-avg (get average-rating profile))
        (rating-count (get total-ratings-received profile))
        (new-avg (/ (+ (* current-avg rating-count) new-rating) (+ rating-count u1)))
        (reputation-adjustment (if (>= new-rating u80) u5 (if (<= new-rating u40) (- u0 u3) u0)))
      )
        (map-set teacher-profiles
          { teacher: teacher }
          (merge profile {
            average-rating: new-avg,
            total-ratings-received: (+ rating-count u1),
            reputation-score: (+ (get reputation-score profile) reputation-adjustment)
          })
        )
        true
      )
      false
    )
  )
)

;; Check if user has sufficient governance weight for proposal
(define-private (has-governance-weight (user principal) (required-weight uint))
  (let (
    (stake-info-opt (map-get? user-stakes { staker: user }))
  )
    (match stake-info-opt
      stake-info (>= (get governance-weight stake-info) required-weight)
      false
    )
  )
)

;; Calculate governance voting weight based on stake and reputation
(define-private (calculate-voting-weight (staker principal))
  (let (
    (stake-info-opt (map-get? user-stakes { staker: staker }))
    (teacher-profile-opt (map-get? teacher-profiles { teacher: staker }))
  )
    (let (
      (stake-weight (match stake-info-opt stake-info (/ (get staked-amount stake-info) u100) u0))
      (reputation-weight (match teacher-profile-opt profile (/ (get reputation-score profile) u10) u0))
    )
      (+ stake-weight reputation-weight)
    )
  )
)

;; Get next proposal ID
(define-private (get-next-proposal-id)
  (let ((current-id (var-get next-proposal-id)))
    (var-set next-proposal-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Initialize teacher profile
(define-public (register-teacher (languages-taught (list 10 (string-ascii 50)))
                                (teaching-experience uint))
  (let (
    (caller tx-sender)
    (existing-profile (map-get? teacher-profiles { teacher: caller }))
  )
    (asserts! (is-none existing-profile) ERR-UNAUTHORIZED)
    
    (map-set teacher-profiles
      { teacher: caller }
      {
        total-sessions: u0,
        total-hours-taught: u0,
        total-earnings: u0,
        average-rating: u75,  ;; Default starting rating
        total-ratings-received: u0,
        reputation-score: u50,  ;; Default starting reputation
        languages-taught: languages-taught,
        teaching-level: (if (> teaching-experience u5) u5 teaching-experience),
        is-verified: false,
        stake-amount: u0,
        last-active: stacks-block-height,
        withdrawal-pending: u0
      }
    )
    
    (ok true)
  )
)

;; Record completed session and calculate rewards
(define-public (record-session-completion (session-id uint)
                                         (teacher principal)
                                         (learner principal)
                                         (duration-hours uint)
                                         (learner-rating uint))
  (let (
    (base-reward (* duration-hours BASE-REWARD-PER-HOUR))
    (teacher-profile-opt (map-get? teacher-profiles { teacher: teacher }))
  )
    (asserts! (and (<= learner-rating u100) (>= learner-rating u0)) ERR-INVALID-RATING)
    (asserts! (is-some teacher-profile-opt) ERR-TEACHER-NOT-FOUND)
    (asserts! (>= learner-rating MIN-RATING-FOR-REWARD) ERR-INVALID-RATING)
    
    (let (
      (teacher-profile (unwrap-panic teacher-profile-opt))
      (consistency-score (get reputation-score teacher-profile))
      (quality-bonus (calculate-quality-bonus base-reward learner-rating consistency-score))
      (total-reward (+ base-reward quality-bonus))
    )
      ;; Record session reward details
      (map-set session-rewards
        { session-id: session-id }
        {
          teacher: teacher,
          learner: learner,
          duration-hours: duration-hours,
          base-reward: base-reward,
          quality-bonus: quality-bonus,
          total-reward: total-reward,
          learner-rating: learner-rating,
          is-paid: false,
          payment-date: u0,
          session-date: stacks-block-height
        }
      )
      
      ;; Update teacher profile
      (map-set teacher-profiles
        { teacher: teacher }
        (merge teacher-profile {
          total-sessions: (+ (get total-sessions teacher-profile) u1),
          total-hours-taught: (+ (get total-hours-taught teacher-profile) duration-hours),
          last-active: stacks-block-height
        })
      )
      
      ;; Update teacher reputation
      (update-teacher-reputation teacher learner-rating)
      
      (ok total-reward)
    )
  )
)

;; Distribute reward to teacher
(define-public (distribute-reward (session-id uint))
  (let (
    (session-reward-opt (map-get? session-rewards { session-id: session-id }))
  )
    (asserts! (is-some session-reward-opt) ERR-SESSION-NOT-FOUND)
    
    (let (
      (session-reward (unwrap-panic session-reward-opt))
      (teacher (get teacher session-reward))
      (reward-amount (get total-reward session-reward))
    )
      (asserts! (not (get is-paid session-reward)) ERR-ALREADY-REWARDED)
      (asserts! (<= reward-amount (var-get reward-pool-balance)) ERR-INSUFFICIENT-BALANCE)
      
      ;; Transfer tokens from reward pool to teacher
      (try! (ft-mint? peer-lang-token reward-amount teacher))
      
      ;; Update reward pool balance
      (var-set reward-pool-balance (- (var-get reward-pool-balance) reward-amount))
      
      ;; Mark session as paid
      (map-set session-rewards
        { session-id: session-id }
        (merge session-reward {
          is-paid: true,
          payment-date: stacks-block-height
        })
      )
      
      ;; Update teacher total earnings
      (let (
        (teacher-profile (unwrap-panic (map-get? teacher-profiles { teacher: teacher })))
      )
        (map-set teacher-profiles
          { teacher: teacher }
          (merge teacher-profile {
            total-earnings: (+ (get total-earnings teacher-profile) reward-amount)
          })
        )
      )
      
      (ok reward-amount)
    )
  )
)

;; Stake tokens for premium features and governance rights
(define-public (stake-tokens (amount uint) (lock-period uint))
  (let (
    (caller tx-sender)
    (user-balance (ft-get-balance peer-lang-token caller))
  )
    (asserts! (>= user-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (>= amount STAKE-REQUIREMENT) ERR-INSUFFICIENT-STAKE)
    
    ;; Transfer tokens to contract
    (try! (ft-transfer? peer-lang-token amount caller (as-contract tx-sender)))
    
    ;; Record stake
    (map-set user-stakes
      { staker: caller }
      {
        staked-amount: amount,
        stake-date: stacks-block-height,
        unlock-height: (+ stacks-block-height lock-period),
        premium-features-active: true,
        governance-weight: (calculate-voting-weight caller)
      }
    )
    
    (ok true)
  )
)

;; Create governance proposal
(define-public (create-proposal (title (string-ascii 100))
                               (description (string-ascii 500))
                               (proposal-type (string-ascii 30))
                               (execution-payload (optional (string-ascii 200))))
  (let (
    (caller tx-sender)
    (new-proposal-id (get-next-proposal-id))
    (min-votes (/ (var-get total-supply) u100))  ;; Require 1% of total supply to vote
  )
    (asserts! (has-governance-weight caller u100) ERR-UNAUTHORIZED)  ;; Require minimum governance weight
    
    (map-set governance-proposals
      { proposal-id: new-proposal-id }
      {
        proposer: caller,
        title: title,
        description: description,
        proposal-type: proposal-type,
        voting-start: stacks-block-height,
        voting-end: (+ stacks-block-height GOVERNANCE-VOTING-PERIOD),
        votes-for: u0,
        votes-against: u0,
        min-votes-required: min-votes,
        is-executed: false,
        execution-payload: execution-payload
      }
    )
    
    (ok new-proposal-id)
  )
)

;; Vote on governance proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (let (
    (caller tx-sender)
    (proposal-opt (map-get? governance-proposals { proposal-id: proposal-id }))
    (voting-weight (calculate-voting-weight caller))
  )
    (asserts! (is-some proposal-opt) ERR-PROPOSAL-NOT-FOUND)
    (asserts! (> voting-weight u0) ERR-UNAUTHORIZED)
    
    (let (
      (proposal (unwrap-panic proposal-opt))
      (existing-vote (map-get? user-votes { voter: caller, proposal-id: proposal-id }))
    )
      (asserts! (<= stacks-block-height (get voting-end proposal)) ERR-VOTING-CLOSED)
      (asserts! (is-none existing-vote) ERR-ALREADY-REWARDED)  ;; Can't vote twice
      
      ;; Record vote
      (map-set user-votes
        { voter: caller, proposal-id: proposal-id }
        {
          vote: support,
          weight: voting-weight,
          vote-date: stacks-block-height
        }
      )
      
      ;; Update proposal vote counts
      (if support
        (map-set governance-proposals
          { proposal-id: proposal-id }
          (merge proposal { votes-for: (+ (get votes-for proposal) voting-weight) })
        )
        (map-set governance-proposals
          { proposal-id: proposal-id }
          (merge proposal { votes-against: (+ (get votes-against proposal) voting-weight) })
        )
      )
      
      (ok true)
    )
  )
)

;; Read-only Functions

;; Get teacher profile
(define-read-only (get-teacher-profile (teacher principal))
  (map-get? teacher-profiles { teacher: teacher })
)

;; Get session reward details
(define-read-only (get-session-reward (session-id uint))
  (map-get? session-rewards { session-id: session-id })
)

;; Get user stake information
(define-read-only (get-stake-info (staker principal))
  (map-get? user-stakes { staker: staker })
)

;; Get governance proposal
(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

;; Get token balance
(define-read-only (get-balance (user principal))
  (ft-get-balance peer-lang-token user)
)

;; Get total token supply
(define-read-only (get-total-supply)
  (ft-get-supply peer-lang-token)
)

;; Get reward pool balance
(define-read-only (get-reward-pool-balance)
  (var-get reward-pool-balance)
)

;; Get platform statistics
(define-read-only (get-platform-statistics)
  {
    total-supply: (ft-get-supply peer-lang-token),
    reward-pool-balance: (var-get reward-pool-balance),
    treasury-balance: (var-get treasury-balance),
    next-proposal-id: (var-get next-proposal-id)
  }
)
