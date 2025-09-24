;; Progress Tracking NFT Contract
;; Issues and manages NFT certificates for language learning milestones and achievements
;; Provides verifiable proof of language competency and skill progression

;; NFT Definition
(define-non-fungible-token language-achievement-nft uint)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-MINTED (err u202))
(define-constant ERR-INVALID-ACHIEVEMENT (err u203))
(define-constant ERR-INSUFFICIENT-PROGRESS (err u204))
(define-constant ERR-INVALID-LEVEL (err u205))
(define-constant ERR-TRANSFER-NOT-ALLOWED (err u206))

;; Achievement Levels
(define-constant BEGINNER-LEVEL u1)
(define-constant ELEMENTARY-LEVEL u2)
(define-constant INTERMEDIATE-LEVEL u3)
(define-constant UPPER-INTERMEDIATE-LEVEL u4)
(define-constant ADVANCED-LEVEL u5)
(define-constant PROFICIENT-LEVEL u6)

;; Skill Categories
(define-constant SPEAKING-SKILL "speaking")
(define-constant LISTENING-SKILL "listening")
(define-constant READING-SKILL "reading")
(define-constant WRITING-SKILL "writing")
(define-constant GRAMMAR-SKILL "grammar")
(define-constant VOCABULARY-SKILL "vocabulary")

;; Data Variables
(define-data-var next-nft-id uint u1)
(define-data-var total-achievements-minted uint u0)
(define-data-var contract-admin principal tx-sender)

;; Achievement Metadata Structure
(define-map nft-metadata
  { token-id: uint }
  {
    recipient: principal,
    language: (string-ascii 50),
    skill-category: (string-ascii 20),
    achievement-level: uint,
    achievement-name: (string-ascii 100),
    description: (string-ascii 300),
    requirements-met: (list 10 (string-ascii 100)),
    verification-data: {
      sessions-completed: uint,
      hours-practiced: uint,
      test-scores: (list 5 uint),
      peer-validations: uint,
      instructor-approval: bool
    },
    issue-date: uint,
    expiry-date: (optional uint),
    issuing-institution: (optional (string-ascii 100)),
    certificate-hash: (string-ascii 64)
  }
)

;; User Progress Tracking
(define-map user-progress
  { learner: principal, language: (string-ascii 50) }
  {
    current-level: uint,
    skills-progress: {
      speaking: uint,
      listening: uint,
      reading: uint,
      writing: uint,
      grammar: uint,
      vocabulary: uint
    },
    total-study-hours: uint,
    sessions-completed: uint,
    achievements-earned: (list 50 uint),
    last-updated: uint,
    streak-days: uint,
    milestone-points: uint
  }
)

;; Achievement Requirements
(define-map achievement-requirements
  { skill: (string-ascii 20), level: uint }
  {
    min-sessions: uint,
    min-hours: uint,
    min-test-score: uint,
    required-skills: (list 5 (string-ascii 20)),
    peer-validations-needed: uint,
    instructor-approval-required: bool
  }
)

;; User Achievement History
(define-map achievement-history
  { learner: principal }
  {
    total-nfts-earned: uint,
    languages-studied: (list 20 (string-ascii 50)),
    highest-level-achieved: uint,
    first-achievement-date: uint,
    recent-achievements: (list 10 uint),
    reputation-score: uint
  }
)

;; Certificate Verification Registry
(define-map certificate-registry
  { certificate-hash: (string-ascii 64) }
  {
    token-id: uint,
    is-valid: bool,
    verification-count: uint,
    last-verified: uint
  }
)

;; Skill Assessment Records
(define-map skill-assessments
  { learner: principal, skill: (string-ascii 20), assessment-date: uint }
  {
    score: uint,
    max-score: uint,
    assessment-type: (string-ascii 30),
    assessor: principal,
    notes: (optional (string-ascii 200)),
    is-verified: bool
  }
)

;; Private Functions

;; Get next available NFT ID
(define-private (get-next-nft-id)
  (let ((current-id (var-get next-nft-id)))
    (var-set next-nft-id (+ current-id u1))
    current-id
  )
)

;; Validate achievement level
(define-private (is-valid-level (level uint))
  (and (>= level u1) (<= level u6))
)

;; Check if user meets achievement requirements
(define-private (meets-achievement-requirements (learner principal)
                                               (language (string-ascii 50))
                                               (skill (string-ascii 20))
                                               (target-level uint))
  (let (
    (progress-opt (map-get? user-progress { learner: learner, language: language }))
    (requirements-opt (map-get? achievement-requirements { skill: skill, level: target-level }))
  )
    (if (is-some progress-opt)
      (if (is-some requirements-opt)
        (let (
          (progress-data (unwrap-panic progress-opt))
          (requirements (unwrap-panic requirements-opt))
        )
          (and 
            (>= (get sessions-completed progress-data) (get min-sessions requirements))
            (>= (get total-study-hours progress-data) (get min-hours requirements))
            (>= (get current-level progress-data) target-level)
          )
        )
        false
      )
      false
    )
  )
)

;; Calculate achievement points based on level and skill
(define-private (calculate-achievement-points (level uint) (skill (string-ascii 20)))
  (let (
    (base-points (* level u10))
    (skill-multiplier (if (or (is-eq skill SPEAKING-SKILL) (is-eq skill WRITING-SKILL)) u2 u1))
  )
    (* base-points skill-multiplier)
  )
)

;; Generate certificate hash
(define-private (generate-certificate-hash (recipient principal)
                                          (language (string-ascii 50))
                                          (skill (string-ascii 20))
                                          (level uint)
                                          (timestamp uint))
  ;; Simplified hash generation for this example
  "abcd1234567890efgh1234567890ijkl1234567890mnop1234567890qrst1234"
)

;; Public Functions

;; Initialize achievement requirements (only contract owner)
(define-public (initialize-achievement-requirements)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    
    ;; Set requirements for different levels and skills
    (map-set achievement-requirements
      { skill: SPEAKING-SKILL, level: BEGINNER-LEVEL }
      { min-sessions: u5, min-hours: u10, min-test-score: u60, required-skills: (list SPEAKING-SKILL), peer-validations-needed: u2, instructor-approval-required: false }
    )
    
    (map-set achievement-requirements
      { skill: SPEAKING-SKILL, level: INTERMEDIATE-LEVEL }
      { min-sessions: u15, min-hours: u30, min-test-score: u75, required-skills: (list SPEAKING-SKILL LISTENING-SKILL), peer-validations-needed: u3, instructor-approval-required: true }
    )
    
    (map-set achievement-requirements
      { skill: WRITING-SKILL, level: ADVANCED-LEVEL }
      { min-sessions: u25, min-hours: u50, min-test-score: u85, required-skills: (list WRITING-SKILL GRAMMAR-SKILL VOCABULARY-SKILL), peer-validations-needed: u5, instructor-approval-required: true }
    )
    
    (ok true)
  )
)

;; Update user progress
(define-public (update-progress (learner principal)
                               (language (string-ascii 50))
                               (skill-updates { speaking: uint, listening: uint, reading: uint, writing: uint, grammar: uint, vocabulary: uint })
                               (hours-added uint)
                               (sessions-added uint))
  (let (
    (existing-progress (default-to 
      {
        current-level: u1,
        skills-progress: { speaking: u0, listening: u0, reading: u0, writing: u0, grammar: u0, vocabulary: u0 },
        total-study-hours: u0,
        sessions-completed: u0,
        achievements-earned: (list),
        last-updated: u0,
        streak-days: u0,
        milestone-points: u0
      }
      (map-get? user-progress { learner: learner, language: language })
    ))
  )
    (map-set user-progress
      { learner: learner, language: language }
      {
        current-level: (get current-level existing-progress),
        skills-progress: {
          speaking: (+ (get speaking (get skills-progress existing-progress)) (get speaking skill-updates)),
          listening: (+ (get listening (get skills-progress existing-progress)) (get listening skill-updates)),
          reading: (+ (get reading (get skills-progress existing-progress)) (get reading skill-updates)),
          writing: (+ (get writing (get skills-progress existing-progress)) (get writing skill-updates)),
          grammar: (+ (get grammar (get skills-progress existing-progress)) (get grammar skill-updates)),
          vocabulary: (+ (get vocabulary (get skills-progress existing-progress)) (get vocabulary skill-updates))
        },
        total-study-hours: (+ (get total-study-hours existing-progress) hours-added),
        sessions-completed: (+ (get sessions-completed existing-progress) sessions-added),
        achievements-earned: (get achievements-earned existing-progress),
        last-updated: stacks-block-height,
        streak-days: (get streak-days existing-progress),
        milestone-points: (get milestone-points existing-progress)
      }
    )
    (ok true)
  )
)

;; Mint achievement NFT
(define-public (mint-achievement-nft (recipient principal)
                                    (language (string-ascii 50))
                                    (skill-category (string-ascii 20))
                                    (achievement-level uint)
                                    (achievement-name (string-ascii 100))
                                    (description (string-ascii 300)))
  (let (
    (new-nft-id (get-next-nft-id))
    (cert-hash (generate-certificate-hash recipient language skill-category achievement-level stacks-block-height))
  )
    ;; Validate inputs
    (asserts! (is-valid-level achievement-level) ERR-INVALID-LEVEL)
    (asserts! (meets-achievement-requirements recipient language skill-category achievement-level) ERR-INSUFFICIENT-PROGRESS)
    
    ;; Mint the NFT
    (try! (nft-mint? language-achievement-nft new-nft-id recipient))
    
    ;; Store metadata
    (map-set nft-metadata
      { token-id: new-nft-id }
      {
        recipient: recipient,
        language: language,
        skill-category: skill-category,
        achievement-level: achievement-level,
        achievement-name: achievement-name,
        description: description,
        requirements-met: (list),
        verification-data: {
          sessions-completed: u0,
          hours-practiced: u0,
          test-scores: (list),
          peer-validations: u0,
          instructor-approval: false
        },
        issue-date: stacks-block-height,
        expiry-date: none,
        issuing-institution: none,
        certificate-hash: cert-hash
      }
    )
    
    ;; Register certificate
    (map-set certificate-registry
      { certificate-hash: cert-hash }
      {
        token-id: new-nft-id,
        is-valid: true,
        verification-count: u0,
        last-verified: stacks-block-height
      }
    )
    
    ;; Update achievement history
    (let (
      (history (default-to
        {
          total-nfts-earned: u0,
          languages-studied: (list),
          highest-level-achieved: u0,
          first-achievement-date: stacks-block-height,
          recent-achievements: (list),
          reputation-score: u0
        }
        (map-get? achievement-history { learner: recipient })
      ))
    )
      (map-set achievement-history
        { learner: recipient }
        (merge history {
          total-nfts-earned: (+ (get total-nfts-earned history) u1),
          highest-level-achieved: (if (> achievement-level (get highest-level-achieved history)) achievement-level (get highest-level-achieved history)),
          reputation-score: (+ (get reputation-score history) (calculate-achievement-points achievement-level skill-category))
        })
      )
    )
    
    (var-set total-achievements-minted (+ (var-get total-achievements-minted) u1))
    (ok new-nft-id)
  )
)

;; Record skill assessment
(define-public (record-skill-assessment (learner principal)
                                       (skill (string-ascii 20))
                                       (score uint)
                                       (max-score uint)
                                       (assessment-type (string-ascii 30))
                                       (notes (optional (string-ascii 200))))
  (let (
    (assessment-key { learner: learner, skill: skill, assessment-date: stacks-block-height })
  )
    (map-set skill-assessments
      assessment-key
      {
        score: score,
        max-score: max-score,
        assessment-type: assessment-type,
        assessor: tx-sender,
        notes: notes,
        is-verified: false
      }
    )
    (ok true)
  )
)

;; Verify certificate
(define-public (verify-certificate (certificate-hash (string-ascii 64)))
  (let (
    (cert-data-opt (map-get? certificate-registry { certificate-hash: certificate-hash }))
  )
    (match cert-data-opt
      cert-data (
        if (get is-valid cert-data)
          (begin
            (map-set certificate-registry
              { certificate-hash: certificate-hash }
              (merge cert-data {
                verification-count: (+ (get verification-count cert-data) u1),
                last-verified: stacks-block-height
              })
            )
            (ok { valid: true, token-id: (get token-id cert-data) })
          )
          (ok { valid: false, token-id: u0 })
      )
      (ok { valid: false, token-id: u0 })
    )
  )
)

;; Transfer restriction (achievements are non-transferable)
(define-public (transfer (id uint) (sender principal) (recipient principal))
  ERR-TRANSFER-NOT-ALLOWED
)

;; Read-only Functions

;; Get NFT metadata
(define-read-only (get-nft-metadata (token-id uint))
  (map-get? nft-metadata { token-id: token-id })
)

;; Get user progress
(define-read-only (get-user-progress (learner principal) (language (string-ascii 50)))
  (map-get? user-progress { learner: learner, language: language })
)

;; Get achievement history
(define-read-only (get-achievement-history (learner principal))
  (map-get? achievement-history { learner: learner })
)

;; Get achievement requirements
(define-read-only (get-achievement-requirements (skill (string-ascii 20)) (level uint))
  (map-get? achievement-requirements { skill: skill, level: level })
)

;; Get total achievements minted
(define-read-only (get-total-achievements)
  (var-get total-achievements-minted)
)

;; Get NFT owner
(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? language-achievement-nft token-id))
)

;; Get last token ID
(define-read-only (get-last-token-id)
  (ok (- (var-get next-nft-id) u1))
)

;; Get token URI (returns metadata)
(define-read-only (get-token-uri (token-id uint))
  (ok (some "https://peer-lang-exchange.com/nft/metadata/{id}"))
)
