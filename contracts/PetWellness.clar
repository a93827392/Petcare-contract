;; Pet Wellness & Activity Tracking System
;; Tracks pet activities, wellness milestones, and provides health insights
;; Integrates with insurance system for premium adjustments and community challenges

(define-constant ERR_UNAUTHORIZED (err u600))
(define-constant ERR_PET_NOT_FOUND (err u601))
(define-constant ERR_INVALID_ACTIVITY (err u602))
(define-constant ERR_ACTIVITY_NOT_FOUND (err u603))
(define-constant ERR_GOAL_NOT_FOUND (err u604))
(define-constant ERR_MILESTONE_NOT_FOUND (err u605))
(define-constant ERR_CHALLENGE_NOT_FOUND (err u606))
(define-constant ERR_ALREADY_PARTICIPATING (err u607))
(define-constant ERR_INVALID_PARAMETERS (err u608))

;; Activity types and scoring
(define-constant ACTIVITY_WALK "walk")
(define-constant ACTIVITY_PLAY "playtime")
(define-constant ACTIVITY_EXERCISE "exercise")
(define-constant ACTIVITY_TRAINING "training")
(define-constant ACTIVITY_SOCIAL "social")

;; Wellness scoring
(define-constant BASE_WELLNESS_SCORE u100)
(define-constant MAX_WELLNESS_SCORE u200)
(define-constant DAILY_ACTIVITY_TARGET u60) ;; minutes
(define-constant WEEKLY_SOCIAL_TARGET u2) ;; interactions

;; Data variables
(define-data-var next-activity-id uint u1)
(define-data-var next-goal-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-challenge-id uint u1)

;; Pet activity logs
(define-map pet-activities
  { activity-id: uint }
  {
    pet-id: uint,
    owner: principal,
    activity-type: (string-ascii 20),
    duration-minutes: uint,
    intensity: uint, ;; 1-5 scale
    location: (string-ascii 100),
    notes: (string-ascii 200),
    logged-date: uint,
    verified-by-community: bool
  }
)

;; Pet wellness profiles
(define-map pet-wellness
  { pet-id: uint }
  {
    current-wellness-score: uint,
    total-activities: uint,
    total-active-minutes: uint,
    last-activity-date: uint,
    weekly-goal-minutes: uint,
    monthly-social-interactions: uint,
    milestone-count: uint,
    premium-discount: uint
  }
)

;; Activity goals and targets
(define-map wellness-goals
  { goal-id: uint }
  {
    pet-id: uint,
    goal-type: (string-ascii 30),
    target-value: uint,
    current-progress: uint,
    start-date: uint,
    end-date: uint,
    reward-amount: uint,
    achieved: bool,
    set-by: principal
  }
)

;; Wellness milestones
(define-map wellness-milestones
  { milestone-id: uint }
  {
    pet-id: uint,
    milestone-type: (string-ascii 50),
    description: (string-ascii 200),
    achieved-date: uint,
    wellness-boost: uint,
    community-recognition: bool
  }
)

;; Community wellness challenges
(define-map community-challenges
  { challenge-id: uint }
  {
    title: (string-ascii 80),
    description: (string-ascii 250),
    challenge-type: (string-ascii 30),
    target-metric: uint,
    start-date: uint,
    end-date: uint,
    max-participants: uint,
    current-participants: uint,
    reward-pool: uint,
    created-by: principal
  }
)

;; Challenge participation tracking
(define-map challenge-participants
  { challenge-id: uint, participant: principal }
  {
    pet-id: uint,
    joined-date: uint,
    current-progress: uint,
    completed: bool,
    reward-claimed: bool
  }
)

;; Log pet activity
(define-public (log-activity 
  (pet-id uint)
  (activity-type (string-ascii 20))
  (duration-minutes uint)
  (intensity uint)
  (location (string-ascii 100))
  (notes (string-ascii 200))
)
  (let (
    (activity-id (var-get next-activity-id))
    (current-wellness (default-to {
      current-wellness-score: BASE_WELLNESS_SCORE,
      total-activities: u0,
      total-active-minutes: u0,
      last-activity-date: u0,
      weekly-goal-minutes: DAILY_ACTIVITY_TARGET,
      monthly-social-interactions: u0,
      milestone-count: u0,
      premium-discount: u0
    } (map-get? pet-wellness { pet-id: pet-id })))
  )
    (asserts! (> duration-minutes u0) ERR_INVALID_ACTIVITY)
    (asserts! (and (>= intensity u1) (<= intensity u5)) ERR_INVALID_PARAMETERS)
    (asserts! (> (len activity-type) u0) ERR_INVALID_ACTIVITY)
    
    (map-set pet-activities
      { activity-id: activity-id }
      {
        pet-id: pet-id,
        owner: tx-sender,
        activity-type: activity-type,
        duration-minutes: duration-minutes,
        intensity: intensity,
        location: location,
        notes: notes,
        logged-date: stacks-block-height,
        verified-by-community: false
      }
    )
    
    (map-set pet-wellness
      { pet-id: pet-id }
      (merge current-wellness {
        total-activities: (+ (get total-activities current-wellness) u1),
        total-active-minutes: (+ (get total-active-minutes current-wellness) duration-minutes),
        last-activity-date: stacks-block-height
      })
    )
    
    (var-set next-activity-id (+ activity-id u1))
    (unwrap-panic (update-wellness-score pet-id))
    (unwrap-panic (check-milestone-achievements pet-id))
    (ok activity-id)
  )
)

;; Set wellness goals for pets
(define-public (set-wellness-goal
  (pet-id uint)
  (goal-type (string-ascii 30))
  (target-value uint)
  (duration-days uint)
)
  (let (
    (goal-id (var-get next-goal-id))
    (current-block stacks-block-height)
    (end-date (+ current-block (* duration-days u144)))
  )
    (asserts! (> target-value u0) ERR_INVALID_PARAMETERS)
    (asserts! (and (> duration-days u0) (<= duration-days u90)) ERR_INVALID_PARAMETERS)
    
    (map-set wellness-goals
      { goal-id: goal-id }
      {
        pet-id: pet-id,
        goal-type: goal-type,
        target-value: target-value,
        current-progress: u0,
        start-date: current-block,
        end-date: end-date,
        reward-amount: (* target-value u1000),
        achieved: false,
        set-by: tx-sender
      }
    )
    
    (var-set next-goal-id (+ goal-id u1))
    (ok goal-id)
  )
)

;; Update wellness score based on activities
(define-private (update-wellness-score (pet-id uint))
  (let (
    (wellness-data (default-to {
      current-wellness-score: BASE_WELLNESS_SCORE,
      total-activities: u0,
      total-active-minutes: u0,
      last-activity-date: u0,
      weekly-goal-minutes: DAILY_ACTIVITY_TARGET,
      monthly-social-interactions: u0,
      milestone-count: u0,
      premium-discount: u0
    } (map-get? pet-wellness { pet-id: pet-id })))
    (current-block stacks-block-height)
    (days-since-activity (if (> (get last-activity-date wellness-data) u0)
                          (/ (- current-block (get last-activity-date wellness-data)) u144)
                          u999))
  )
    (let (
      (activity-bonus (if (<= days-since-activity u1) u10 u0))
      (consistency-bonus (if (> (get total-activities wellness-data) u30) u15 
                          (if (> (get total-activities wellness-data) u15) u10 u5)))
      (new-score (+ BASE_WELLNESS_SCORE activity-bonus consistency-bonus))
      (final-score (if (> new-score MAX_WELLNESS_SCORE) MAX_WELLNESS_SCORE new-score))
      (discount (calculate-premium-discount final-score))
    )
      (map-set pet-wellness
        { pet-id: pet-id }
        (merge wellness-data {
          current-wellness-score: final-score,
          premium-discount: discount
        })
      )
      (ok final-score)
    )
  )
)

;; Check and award milestones
(define-private (check-milestone-achievements (pet-id uint))
  (let (
    (wellness-data-result (map-get? pet-wellness { pet-id: pet-id }))
  )
    (match wellness-data-result
      wellness-data
        (let (
          (total-activities (get total-activities wellness-data))
          (total-minutes (get total-active-minutes wellness-data))
        )
          (begin
            ;; Check for first milestone - ignoring errors
            (if (and (>= total-activities u10) (< (get milestone-count wellness-data) u1))
              (unwrap-panic (award-milestone pet-id "first-10-activities" "Completed 10 activities" u5))
              u0
            )
            ;; Check for second milestone - ignoring errors
            (if (and (>= total-minutes u600) (< (get milestone-count wellness-data) u2))
              (unwrap-panic (award-milestone pet-id "active-pet" "10+ hours of activity" u10))
              u0
            )
            (ok true)
          )
        )
      ;; Pet not found in wellness data, return error
      ERR_PET_NOT_FOUND
    )
  )
)

;; Award milestone to pet
(define-private (award-milestone (pet-id uint) (milestone-type (string-ascii 50)) (description (string-ascii 200)) (wellness-boost uint))
  (let (
    (milestone-id (var-get next-milestone-id))
    (wellness-data (unwrap! (map-get? pet-wellness { pet-id: pet-id }) ERR_PET_NOT_FOUND))
  )
    (map-set wellness-milestones
      { milestone-id: milestone-id }
      {
        pet-id: pet-id,
        milestone-type: milestone-type,
        description: description,
        achieved-date: stacks-block-height,
        wellness-boost: wellness-boost,
        community-recognition: true
      }
    )
    
    (map-set pet-wellness
      { pet-id: pet-id }
      (merge wellness-data {
        milestone-count: (+ (get milestone-count wellness-data) u1),
        current-wellness-score: (+ (get current-wellness-score wellness-data) wellness-boost)
      })
    )
    
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

;; Calculate premium discount based on wellness score
(define-private (calculate-premium-discount (wellness-score uint))
  (if (>= wellness-score u180) u15 ;; 15% discount
    (if (>= wellness-score u160) u10 ;; 10% discount
      (if (>= wellness-score u140) u5  ;; 5% discount
        u0))) ;; No discount
)

;; Create community wellness challenge
(define-public (create-wellness-challenge
  (title (string-ascii 80))
  (description (string-ascii 250))
  (challenge-type (string-ascii 30))
  (target-metric uint)
  (duration-days uint)
  (max-participants uint)
)
  (let (
    (challenge-id (var-get next-challenge-id))
    (current-block stacks-block-height)
    (end-date (+ current-block (* duration-days u144)))
  )
    (asserts! (> (len title) u0) ERR_INVALID_PARAMETERS)
    (asserts! (> target-metric u0) ERR_INVALID_PARAMETERS)
    (asserts! (and (> duration-days u0) (<= duration-days u30)) ERR_INVALID_PARAMETERS)
    
    (map-set community-challenges
      { challenge-id: challenge-id }
      {
        title: title,
        description: description,
        challenge-type: challenge-type,
        target-metric: target-metric,
        start-date: current-block,
        end-date: end-date,
        max-participants: max-participants,
        current-participants: u0,
        reward-pool: (* target-metric u500),
        created-by: tx-sender
      }
    )
    
    (var-set next-challenge-id (+ challenge-id u1))
    (ok challenge-id)
  )
)

;; Join wellness challenge
(define-public (join-wellness-challenge (challenge-id uint) (pet-id uint))
  (let (
    (challenge-data (unwrap! (map-get? community-challenges { challenge-id: challenge-id }) ERR_CHALLENGE_NOT_FOUND))
    (participant-key { challenge-id: challenge-id, participant: tx-sender })
    (existing-participation (map-get? challenge-participants participant-key))
  )
    (asserts! (is-none existing-participation) ERR_ALREADY_PARTICIPATING)
    (asserts! (< (get current-participants challenge-data) (get max-participants challenge-data)) ERR_INVALID_PARAMETERS)
    
    (map-set challenge-participants
      participant-key
      {
        pet-id: pet-id,
        joined-date: stacks-block-height,
        current-progress: u0,
        completed: false,
        reward-claimed: false
      }
    )
    
    (map-set community-challenges
      { challenge-id: challenge-id }
      (merge challenge-data { current-participants: (+ (get current-participants challenge-data) u1) })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-pet-wellness (pet-id uint))
  (map-get? pet-wellness { pet-id: pet-id })
)

(define-read-only (get-activity (activity-id uint))
  (map-get? pet-activities { activity-id: activity-id })
)

(define-read-only (get-wellness-goal (goal-id uint))
  (map-get? wellness-goals { goal-id: goal-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? wellness-milestones { milestone-id: milestone-id })
)

(define-read-only (get-community-challenge (challenge-id uint))
  (map-get? community-challenges { challenge-id: challenge-id })
)

(define-read-only (get-challenge-participation (challenge-id uint) (participant principal))
  (map-get? challenge-participants { challenge-id: challenge-id, participant: participant })
)

(define-read-only (calculate-wellness-insights (pet-id uint))
  (let (
    (wellness-data (default-to {
      current-wellness-score: BASE_WELLNESS_SCORE,
      total-activities: u0,
      total-active-minutes: u0,
      last-activity-date: u0,
      weekly-goal-minutes: DAILY_ACTIVITY_TARGET,
      monthly-social-interactions: u0,
      milestone-count: u0,
      premium-discount: u0
    } (map-get? pet-wellness { pet-id: pet-id })))
  )
    (ok {
      wellness-score: (get current-wellness-score wellness-data),
      activity-level: (if (> (get total-active-minutes wellness-data) u1200) "high"
                       (if (> (get total-active-minutes wellness-data) u600) "moderate" "low")),
      premium-discount: (get premium-discount wellness-data),
      milestones-earned: (get milestone-count wellness-data),
      recommendation: (if (< (get current-wellness-score wellness-data) u120) 
                       "Increase activity frequency" 
                       "Maintain current routine")
    })
  )
)

(define-read-only (get-wellness-stats)
  {
    total-activities: (- (var-get next-activity-id) u1),
    total-goals: (- (var-get next-goal-id) u1),
    total-milestones: (- (var-get next-milestone-id) u1),
    active-challenges: (- (var-get next-challenge-id) u1)
  }
)
