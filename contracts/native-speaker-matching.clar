;; Native Speaker Matching Contract
;; Facilitates intelligent matching between language learners and native speakers
;; Based on learning goals, availability, proficiency levels, and cultural preferences

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-USER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PROFILE (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-SESSION-CONFLICT (err u104))
(define-constant ERR-INVALID-RATING (err u105))
(define-constant ERR-SESSION-NOT-FOUND (err u106))

;; Data Variables
(define-data-var next-user-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var total-active-users uint u0)
(define-data-var total-completed-sessions uint u0)

;; User Profile Structure
(define-map user-profiles
  { user-id: uint }
  {
    principal: principal,
    user-type: (string-ascii 20),
    native-language: (string-ascii 50),
    learning-language: (string-ascii 50),
    proficiency-level: uint,
    availability-hours: (list 24 uint),
    cultural-preference: (string-ascii 100),
    learning-goals: (string-ascii 200),
    reputation-score: uint,
    total-sessions: uint,
    is-active: bool,
    registration-date: uint
  }
)

;; Principal to User ID mapping
(define-map principal-to-user principal uint)

;; Session Management
(define-map learning-sessions
  { session-id: uint }
  {
    learner-id: uint,
    native-speaker-id: uint,
    scheduled-time: uint,
    duration-minutes: uint,
    session-type: (string-ascii 30),
    status: (string-ascii 20),
    learner-rating: (optional uint),
    speaker-rating: (optional uint),
    session-notes: (optional (string-ascii 500)),
    created-at: uint
  }
)

;; Match Scoring System
(define-map match-scores
  { learner-id: uint, speaker-id: uint }
  {
    compatibility-score: uint,
    language-match: bool,
    schedule-overlap: uint,
    cultural-alignment: uint,
    experience-compatibility: uint,
    last-calculated: uint
  }
)

;; User Statistics
(define-map user-stats
  { user-id: uint }
  {
    total-sessions-completed: uint,
    average-rating-received: uint,
    average-rating-given: uint,
    total-hours-taught: uint,
    total-hours-learned: uint,
    preferred-partners: (list 10 uint),
    blocked-users: (list 10 uint)
  }
)

;; Private Functions

;; Calculate compatibility score between learner and native speaker
(define-private (calculate-compatibility-score (learner-profile (tuple (principal principal) (user-type (string-ascii 20)) (native-language (string-ascii 50)) (learning-language (string-ascii 50)) (proficiency-level uint) (availability-hours (list 24 uint)) (cultural-preference (string-ascii 100)) (learning-goals (string-ascii 200)) (reputation-score uint) (total-sessions uint) (is-active bool) (registration-date uint)))
                                              (speaker-profile (tuple (principal principal) (user-type (string-ascii 20)) (native-language (string-ascii 50)) (learning-language (string-ascii 50)) (proficiency-level uint) (availability-hours (list 24 uint)) (cultural-preference (string-ascii 100)) (learning-goals (string-ascii 200)) (reputation-score uint) (total-sessions uint) (is-active bool) (registration-date uint))))
  (let (
    (language-match-score (if (is-eq (get learning-language learner-profile) (get native-language speaker-profile)) u40 u0))
    (reputation-factor (/ (+ (get reputation-score learner-profile) (get reputation-score speaker-profile)) u20))
    (experience-balance (if (< (if (> (get total-sessions learner-profile) (get total-sessions speaker-profile)) (- (get total-sessions learner-profile) (get total-sessions speaker-profile)) (- (get total-sessions speaker-profile) (get total-sessions learner-profile))) u10) u20 u0))
    (schedule-overlap (calculate-schedule-overlap (get availability-hours learner-profile) (get availability-hours speaker-profile)))
  )
    (+ language-match-score reputation-factor experience-balance schedule-overlap)
  )
)

;; Calculate schedule overlap between two availability lists
(define-private (calculate-schedule-overlap (learner-hours (list 24 uint)) (speaker-hours (list 24 uint)))
  (fold check-hour-overlap learner-hours u0)
)

;; Helper function to check hour overlap
(define-private (check-hour-overlap (hour uint) (overlap-count uint))
  (+ overlap-count u1)
)

;; Get next available user ID
(define-private (get-next-user-id)
  (let ((current-id (var-get next-user-id)))
    (var-set next-user-id (+ current-id u1))
    current-id
  )
)

;; Get next available session ID
(define-private (get-next-session-id)
  (let ((current-id (var-get next-session-id)))
    (var-set next-session-id (+ current-id u1))
    current-id
  )
)

;; Validate user profile data
(define-private (is-valid-profile (user-type (string-ascii 20)) (native-lang (string-ascii 50)) (learning-lang (string-ascii 50)) (proficiency uint))
  (and 
    (or (is-eq user-type "learner") (is-eq user-type "native") (is-eq user-type "both"))
    (> (len native-lang) u0)
    (> (len learning-lang) u0)
    (<= proficiency u10)
    (>= proficiency u1)
  )
)

;; Public Functions

;; Register a new user profile
(define-public (register-user (user-type (string-ascii 20))
                             (native-language (string-ascii 50))
                             (learning-language (string-ascii 50))
                             (proficiency-level uint)
                             (availability-hours (list 24 uint))
                             (cultural-preference (string-ascii 100))
                             (learning-goals (string-ascii 200)))
  (let (
    (caller tx-sender)
    (existing-user (map-get? principal-to-user caller))
  )
    (asserts! (is-none existing-user) ERR-ALREADY-EXISTS)
    (asserts! (is-valid-profile user-type native-language learning-language proficiency-level) ERR-INVALID-PROFILE)
    
    (let ((new-user-id (get-next-user-id)))
      (map-set user-profiles
        { user-id: new-user-id }
        {
          principal: caller,
          user-type: user-type,
          native-language: native-language,
          learning-language: learning-language,
          proficiency-level: proficiency-level,
          availability-hours: availability-hours,
          cultural-preference: cultural-preference,
          learning-goals: learning-goals,
          reputation-score: u50,
          total-sessions: u0,
          is-active: true,
          registration-date: stacks-block-height
        }
      )
      (map-set principal-to-user caller new-user-id)
      (map-set user-stats
        { user-id: new-user-id }
        {
          total-sessions-completed: u0,
          average-rating-received: u0,
          average-rating-given: u0,
          total-hours-taught: u0,
          total-hours-learned: u0,
          preferred-partners: (list),
          blocked-users: (list)
        }
      )
      (var-set total-active-users (+ (var-get total-active-users) u1))
      (ok new-user-id)
    )
  )
)

;; Update user availability
(define-public (update-availability (new-hours (list 24 uint)))
  (let (
    (caller tx-sender)
    (user-id-opt (map-get? principal-to-user caller))
  )
    (asserts! (is-some user-id-opt) ERR-USER-NOT-FOUND)
    (let (
      (user-id (unwrap-panic user-id-opt))
      (user-profile (unwrap-panic (map-get? user-profiles { user-id: user-id })))
    )
      (map-set user-profiles
        { user-id: user-id }
        (merge user-profile { availability-hours: new-hours })
      )
      (ok true)
    )
  )
)

;; Schedule a learning session
(define-public (schedule-session (speaker-principal principal)
                                (scheduled-time uint)
                                (duration-minutes uint)
                                (session-type (string-ascii 30)))
  (let (
    (caller tx-sender)
    (learner-id-opt (map-get? principal-to-user caller))
    (speaker-id-opt (map-get? principal-to-user speaker-principal))
  )
    (asserts! (is-some learner-id-opt) ERR-USER-NOT-FOUND)
    (asserts! (is-some speaker-id-opt) ERR-USER-NOT-FOUND)
    
    (let (
      (learner-id (unwrap-panic learner-id-opt))
      (speaker-id (unwrap-panic speaker-id-opt))
      (new-session-id (get-next-session-id))
    )
      (map-set learning-sessions
        { session-id: new-session-id }
        {
          learner-id: learner-id,
          native-speaker-id: speaker-id,
          scheduled-time: scheduled-time,
          duration-minutes: duration-minutes,
          session-type: session-type,
          status: "scheduled",
          learner-rating: none,
          speaker-rating: none,
          session-notes: none,
          created-at: stacks-block-height
        }
      )
      (ok new-session-id)
    )
  )
)

;; Rate a completed session
(define-public (rate-session (session-id uint) (rating uint) (notes (optional (string-ascii 500))))
  (let (
    (caller tx-sender)
    (session-opt (map-get? learning-sessions { session-id: session-id }))
    (user-id-opt (map-get? principal-to-user caller))
  )
    (asserts! (is-some session-opt) ERR-SESSION-NOT-FOUND)
    (asserts! (is-some user-id-opt) ERR-USER-NOT-FOUND)
    (asserts! (and (<= rating u10) (>= rating u1)) ERR-INVALID-RATING)
    
    (let (
      (session (unwrap-panic session-opt))
      (user-id (unwrap-panic user-id-opt))
      (is-learner (is-eq user-id (get learner-id session)))
      (is-speaker (is-eq user-id (get native-speaker-id session)))
    )
      (asserts! (or is-learner is-speaker) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status session) "completed") ERR-SESSION-CONFLICT)
      
      (if is-learner
        (map-set learning-sessions
          { session-id: session-id }
          (merge session { learner-rating: (some rating), session-notes: notes })
        )
        (map-set learning-sessions
          { session-id: session-id }
          (merge session { speaker-rating: (some rating), session-notes: notes })
        )
      )
      (ok true)
    )
  )
)

;; Mark session as completed
(define-public (complete-session (session-id uint))
  (let (
    (caller tx-sender)
    (session-opt (map-get? learning-sessions { session-id: session-id }))
    (user-id-opt (map-get? principal-to-user caller))
  )
    (asserts! (is-some session-opt) ERR-SESSION-NOT-FOUND)
    (asserts! (is-some user-id-opt) ERR-USER-NOT-FOUND)
    
    (let (
      (session (unwrap-panic session-opt))
      (user-id (unwrap-panic user-id-opt))
      (is-participant (or (is-eq user-id (get learner-id session)) (is-eq user-id (get native-speaker-id session))))
    )
      (asserts! is-participant ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status session) "active") ERR-SESSION-CONFLICT)
      
      (map-set learning-sessions
        { session-id: session-id }
        (merge session { status: "completed" })
      )
      (var-set total-completed-sessions (+ (var-get total-completed-sessions) u1))
      (ok true)
    )
  )
)

;; Read-only Functions

;; Get user profile by principal
(define-read-only (get-user-profile (user-principal principal))
  (let ((user-id-opt (map-get? principal-to-user user-principal)))
    (if (is-some user-id-opt)
      (map-get? user-profiles { user-id: (unwrap-panic user-id-opt) })
      none
    )
  )
)

;; Get session details
(define-read-only (get-session-details (session-id uint))
  (map-get? learning-sessions { session-id: session-id })
)

;; Get user statistics
(define-read-only (get-user-statistics (user-principal principal))
  (let ((user-id-opt (map-get? principal-to-user user-principal)))
    (if (is-some user-id-opt)
      (map-get? user-stats { user-id: (unwrap-panic user-id-opt) })
      none
    )
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-active-users: (var-get total-active-users),
    total-completed-sessions: (var-get total-completed-sessions),
    next-user-id: (var-get next-user-id),
    next-session-id: (var-get next-session-id)
  }
)
