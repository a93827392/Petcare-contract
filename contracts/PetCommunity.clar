;; Pet Community & Social Features Contract
;; Enables pet owners to connect, organize playdates, and build a supportive community

(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_PROFILE_NOT_FOUND (err u501))
(define-constant ERR_PROFILE_EXISTS (err u502))
(define-constant ERR_INVALID_PARAMETERS (err u503))
(define-constant ERR_PLAYDATE_NOT_FOUND (err u504))
(define-constant ERR_EVENT_NOT_FOUND (err u505))
(define-constant ERR_ALREADY_JOINED (err u506))
(define-constant ERR_NOT_PARTICIPANT (err u507))
(define-constant ERR_EVENT_FULL (err u508))

;; Constants
(define-constant MAX_BIO_LENGTH u300)
(define-constant MAX_EVENT_PARTICIPANTS u20)
(define-constant MAX_PLAYDATE_PETS u8)
(define-constant COMMUNITY_REPUTATION_THRESHOLD u50)

;; Data variables
(define-data-var next-playdate-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var next-post-id uint u1)
(define-data-var total-community-members uint u0)

;; Pet owner community profiles
(define-map community-profiles
  { owner: principal }
  {
    display-name: (string-ascii 50),
    bio: (string-ascii 300),
    location: (string-ascii 100),
    interests: (list 5 (string-ascii 30)),
    join-date: uint,
    reputation-score: uint,
    total-playdates-hosted: uint,
    total-playdates-joined: uint,
    community-contributions: uint,
    active: bool
  }
)

;; Pet friendships and social connections
(define-map pet-friendships
  { pet1-id: uint, pet2-id: uint }
  {
    established-date: uint,
    friendship-level: uint, ;; 1-5 scale
    total-playdates: uint,
    last-interaction: uint,
    notes: (string-ascii 200),
    active: bool
  }
)

;; Playdate scheduling and management
(define-map playdates
  { playdate-id: uint }
  {
    organizer: principal,
    title: (string-ascii 80),
    description: (string-ascii 200),
    location: (string-ascii 150),
    scheduled-date: uint,
    duration-hours: uint,
    max-participants: uint,
    current-participants: uint,
    pet-requirements: (string-ascii 100), ;; Age, size, temperament requirements
    status: (string-ascii 20), ;; "scheduled", "active", "completed", "cancelled"
    created-at: uint
  }
)

;; Playdate participants tracking
(define-map playdate-participants
  { playdate-id: uint, participant: principal }
  {
    pet-ids: (list 5 uint),
    joined-at: uint,
    attendance-confirmed: bool,
    feedback-given: bool,
    rating: uint
  }
)

;; Community events and meetups
(define-map community-events
  { event-id: uint }
  {
    organizer: principal,
    event-type: (string-ascii 30), ;; "meetup", "training", "adoption", "fundraiser"
    title: (string-ascii 100),
    description: (string-ascii 300),
    location: (string-ascii 150),
    event-date: uint,
    duration-hours: uint,
    max-participants: uint,
    current-participants: uint,
    entry-fee: uint,
    special-requirements: (string-ascii 200),
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Event participants
(define-map event-participants
  { event-id: uint, participant: principal }
  {
    joined-at: uint,
    fee-paid: bool,
    attendance-confirmed: bool,
    feedback-rating: uint
  }
)

;; Community posts and experience sharing
(define-map community-posts
  { post-id: uint }
  {
    author: principal,
    post-type: (string-ascii 20), ;; "tip", "story", "question", "photo"
    title: (string-ascii 80),
    content: (string-ascii 400),
    pet-related: uint, ;; pet-id if specific to a pet
    likes-count: uint,
    comments-count: uint,
    created-at: uint,
    featured: bool
  }
)

;; Post likes tracking
(define-map post-likes
  { post-id: uint, liker: principal }
  { liked-at: uint }
)

;; Create community profile for pet owner
(define-public (create-community-profile 
    (display-name (string-ascii 50))
    (bio (string-ascii 300))
    (location (string-ascii 100))
    (interests (list 5 (string-ascii 30)))
)
    (let
        (
            (profile-key { owner: tx-sender })
            (existing-profile (map-get? community-profiles profile-key))
            (current-block stacks-block-height)
        )
        (asserts! (is-none existing-profile) ERR_PROFILE_EXISTS)
        (asserts! (> (len display-name) u0) ERR_INVALID_PARAMETERS)
        (asserts! (<= (len bio) MAX_BIO_LENGTH) ERR_INVALID_PARAMETERS)
        
        (map-set community-profiles
            profile-key
            {
                display-name: display-name,
                bio: bio,
                location: location,
                interests: interests,
                join-date: current-block,
                reputation-score: u50, ;; Starting reputation
                total-playdates-hosted: u0,
                total-playdates-joined: u0,
                community-contributions: u0,
                active: true
            }
        )
        
        (var-set total-community-members (+ (var-get total-community-members) u1))
        (ok true)
    )
)

;; Schedule a playdate
(define-public (schedule-playdate
    (title (string-ascii 80))
    (description (string-ascii 200))
    (location (string-ascii 150))
    (scheduled-date uint)
    (duration-hours uint)
    (max-participants uint)
    (pet-requirements (string-ascii 100))
)
    (let
        (
            (playdate-id (var-get next-playdate-id))
            (organizer-profile (unwrap! (map-get? community-profiles { owner: tx-sender }) ERR_PROFILE_NOT_FOUND))
            (current-block stacks-block-height)
        )
        (asserts! (get active organizer-profile) ERR_UNAUTHORIZED)
        (asserts! (> scheduled-date current-block) ERR_INVALID_PARAMETERS)
        (asserts! (and (> duration-hours u0) (<= duration-hours u8)) ERR_INVALID_PARAMETERS)
        (asserts! (and (> max-participants u1) (<= max-participants MAX_PLAYDATE_PETS)) ERR_INVALID_PARAMETERS)
        
        (map-set playdates
            { playdate-id: playdate-id }
            {
                organizer: tx-sender,
                title: title,
                description: description,
                location: location,
                scheduled-date: scheduled-date,
                duration-hours: duration-hours,
                max-participants: max-participants,
                current-participants: u0,
                pet-requirements: pet-requirements,
                status: "scheduled",
                created-at: current-block
            }
        )
        
        ;; Update organizer's hosting count
        (map-set community-profiles
            { owner: tx-sender }
            (merge organizer-profile { 
                total-playdates-hosted: (+ (get total-playdates-hosted organizer-profile) u1),
                reputation-score: (+ (get reputation-score organizer-profile) u5)
            })
        )
        
        (var-set next-playdate-id (+ playdate-id u1))
        (ok playdate-id)
    )
)

;; Join a playdate
(define-public (join-playdate (playdate-id uint) (pet-ids (list 5 uint)))
    (let
        (
            (playdate (unwrap! (map-get? playdates { playdate-id: playdate-id }) ERR_PLAYDATE_NOT_FOUND))
            (participant-key { playdate-id: playdate-id, participant: tx-sender })
            (existing-participant (map-get? playdate-participants participant-key))
            (participant-profile (unwrap! (map-get? community-profiles { owner: tx-sender }) ERR_PROFILE_NOT_FOUND))
            (current-block stacks-block-height)
        )
        (asserts! (is-none existing-participant) ERR_ALREADY_JOINED)
        (asserts! (is-eq (get status playdate) "scheduled") ERR_INVALID_PARAMETERS)
        (asserts! (< (get current-participants playdate) (get max-participants playdate)) ERR_EVENT_FULL)
        (asserts! (> (get scheduled-date playdate) current-block) ERR_INVALID_PARAMETERS)
        (asserts! (> (len pet-ids) u0) ERR_INVALID_PARAMETERS)
        
        (map-set playdate-participants
            participant-key
            {
                pet-ids: pet-ids,
                joined-at: current-block,
                attendance-confirmed: false,
                feedback-given: false,
                rating: u0
            }
        )
        
        ;; Update playdate participant count
        (map-set playdates
            { playdate-id: playdate-id }
            (merge playdate { current-participants: (+ (get current-participants playdate) u1) })
        )
        
        ;; Update participant's joining count
        (map-set community-profiles
            { owner: tx-sender }
            (merge participant-profile { 
                total-playdates-joined: (+ (get total-playdates-joined participant-profile) u1),
                reputation-score: (+ (get reputation-score participant-profile) u2)
            })
        )
        
        (ok true)
    )
)

;; Create community event
(define-public (create-community-event
    (event-type (string-ascii 30))
    (title (string-ascii 100))
    (description (string-ascii 300))
    (location (string-ascii 150))
    (event-date uint)
    (duration-hours uint)
    (max-participants uint)
    (entry-fee uint)
    (requirements (string-ascii 200))
)
    (let
        (
            (event-id (var-get next-event-id))
            (organizer-profile (unwrap! (map-get? community-profiles { owner: tx-sender }) ERR_PROFILE_NOT_FOUND))
            (current-block stacks-block-height)
        )
        (asserts! (get active organizer-profile) ERR_UNAUTHORIZED)
        (asserts! (>= (get reputation-score organizer-profile) COMMUNITY_REPUTATION_THRESHOLD) ERR_UNAUTHORIZED)
        (asserts! (> event-date current-block) ERR_INVALID_PARAMETERS)
        (asserts! (and (> max-participants u0) (<= max-participants MAX_EVENT_PARTICIPANTS)) ERR_INVALID_PARAMETERS)
        
        (map-set community-events
            { event-id: event-id }
            {
                organizer: tx-sender,
                event-type: event-type,
                title: title,
                description: description,
                location: location,
                event-date: event-date,
                duration-hours: duration-hours,
                max-participants: max-participants,
                current-participants: u0,
                entry-fee: entry-fee,
                special-requirements: requirements,
                status: "scheduled",
                created-at: current-block
            }
        )
        
        ;; Reward organizer for community contribution
        (map-set community-profiles
            { owner: tx-sender }
            (merge organizer-profile { 
                community-contributions: (+ (get community-contributions organizer-profile) u1),
                reputation-score: (+ (get reputation-score organizer-profile) u10)
            })
        )
        
        (var-set next-event-id (+ event-id u1))
        (ok event-id)
    )
)

;; Join community event
(define-public (join-event (event-id uint))
    (let
        (
            (event (unwrap! (map-get? community-events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
            (participant-key { event-id: event-id, participant: tx-sender })
            (existing-participant (map-get? event-participants participant-key))
            (current-block stacks-block-height)
        )
        (asserts! (is-none existing-participant) ERR_ALREADY_JOINED)
        (asserts! (is-eq (get status event) "scheduled") ERR_INVALID_PARAMETERS)
        (asserts! (< (get current-participants event) (get max-participants event)) ERR_EVENT_FULL)
        (asserts! (> (get event-date event) current-block) ERR_INVALID_PARAMETERS)
        
        ;; Handle entry fee if required
        (if (> (get entry-fee event) u0)
            (try! (stx-transfer? (get entry-fee event) tx-sender (get organizer event)))
            true
        )
        
        (map-set event-participants
            participant-key
            {
                joined-at: current-block,
                fee-paid: (> (get entry-fee event) u0),
                attendance-confirmed: false,
                feedback-rating: u0
            }
        )
        
        ;; Update event participant count
        (map-set community-events
            { event-id: event-id }
            (merge event { current-participants: (+ (get current-participants event) u1) })
        )
        
        (ok true)
    )
)

;; Create pet friendship
(define-public (create-pet-friendship 
    (pet1-id uint) 
    (pet2-id uint) 
    (notes (string-ascii 200))
)
    (let
        (
            (friendship-key { pet1-id: pet1-id, pet2-id: pet2-id })
            (reverse-key { pet1-id: pet2-id, pet2-id: pet1-id })
            (existing-friendship (map-get? pet-friendships friendship-key))
            (current-block stacks-block-height)
        )
        (asserts! (not (is-eq pet1-id pet2-id)) ERR_INVALID_PARAMETERS)
        (asserts! (and (is-none existing-friendship) (is-none (map-get? pet-friendships reverse-key))) ERR_ALREADY_JOINED)
        
        (map-set pet-friendships
            friendship-key
            {
                established-date: current-block,
                friendship-level: u1, ;; Starting friendship level
                total-playdates: u0,
                last-interaction: current-block,
                notes: notes,
                active: true
            }
        )
        
        (ok true)
    )
)

;; Create community post
(define-public (create-community-post
    (post-type (string-ascii 20))
    (title (string-ascii 80))
    (content (string-ascii 400))
    (pet-related uint)
)
    (let
        (
            (post-id (var-get next-post-id))
            (author-profile (unwrap! (map-get? community-profiles { owner: tx-sender }) ERR_PROFILE_NOT_FOUND))
            (current-block stacks-block-height)
        )
        (asserts! (get active author-profile) ERR_UNAUTHORIZED)
        (asserts! (> (len title) u0) ERR_INVALID_PARAMETERS)
        (asserts! (> (len content) u0) ERR_INVALID_PARAMETERS)
        
        (map-set community-posts
            { post-id: post-id }
            {
                author: tx-sender,
                post-type: post-type,
                title: title,
                content: content,
                pet-related: pet-related,
                likes-count: u0,
                comments-count: u0,
                created-at: current-block,
                featured: false
            }
        )
        
        ;; Reward author for community contribution
        (map-set community-profiles
            { owner: tx-sender }
            (merge author-profile { 
                community-contributions: (+ (get community-contributions author-profile) u1),
                reputation-score: (+ (get reputation-score author-profile) u3)
            })
        )
        
        (var-set next-post-id (+ post-id u1))
        (ok post-id)
    )
)

;; Like a community post
(define-public (like-post (post-id uint))
    (let
        (
            (post (unwrap! (map-get? community-posts { post-id: post-id }) ERR_EVENT_NOT_FOUND))
            (like-key { post-id: post-id, liker: tx-sender })
            (existing-like (map-get? post-likes like-key))
            (current-block stacks-block-height)
        )
        (asserts! (is-none existing-like) ERR_ALREADY_JOINED)
        (asserts! (not (is-eq tx-sender (get author post))) ERR_UNAUTHORIZED)
        
        (map-set post-likes
            like-key
            { liked-at: current-block }
        )
        
        ;; Update post like count
        (map-set community-posts
            { post-id: post-id }
            (merge post { likes-count: (+ (get likes-count post) u1) })
        )
        
        (ok true)
    )
)

;; Rate playdate experience
(define-public (rate-playdate (playdate-id uint) (rating uint))
    (let
        (
            (participant-key { playdate-id: playdate-id, participant: tx-sender })
            (participant-data (unwrap! (map-get? playdate-participants participant-key) ERR_NOT_PARTICIPANT))
            (playdate (unwrap! (map-get? playdates { playdate-id: playdate-id }) ERR_PLAYDATE_NOT_FOUND))
        )
        (asserts! (is-eq (get status playdate) "completed") ERR_INVALID_PARAMETERS)
        (asserts! (not (get feedback-given participant-data)) ERR_ALREADY_JOINED)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_PARAMETERS)
        
        (map-set playdate-participants
            participant-key
            (merge participant-data { feedback-given: true, rating: rating })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-community-profile (owner principal))
    (map-get? community-profiles { owner: owner })
)

(define-read-only (get-playdate (playdate-id uint))
    (map-get? playdates { playdate-id: playdate-id })
)

(define-read-only (get-community-event (event-id uint))
    (map-get? community-events { event-id: event-id })
)

(define-read-only (get-pet-friendship (pet1-id uint) (pet2-id uint))
    (match (map-get? pet-friendships { pet1-id: pet1-id, pet2-id: pet2-id })
        friendship (some friendship)
        (map-get? pet-friendships { pet1-id: pet2-id, pet2-id: pet1-id })
    )
)

(define-read-only (get-community-post (post-id uint))
    (map-get? community-posts { post-id: post-id })
)

(define-read-only (get-playdate-participant (playdate-id uint) (participant principal))
    (map-get? playdate-participants { playdate-id: playdate-id, participant: participant })
)

(define-read-only (get-event-participant (event-id uint) (participant principal))
    (map-get? event-participants { event-id: event-id, participant: participant })
)

(define-read-only (has-liked-post (post-id uint) (user principal))
    (is-some (map-get? post-likes { post-id: post-id, liker: user }))
)

(define-read-only (get-community-stats)
    {
        total-members: (var-get total-community-members),
        total-playdates: (- (var-get next-playdate-id) u1),
        total-events: (- (var-get next-event-id) u1),
        total-posts: (- (var-get next-post-id) u1)
    }
)

;; Get user's community summary
(define-read-only (get-user-community-summary (user principal))
    (let
        (
            (profile (map-get? community-profiles { owner: user }))
        )
        (match profile
            data {
                is-member: true,
                reputation: (get reputation-score data),
                playdates-hosted: (get total-playdates-hosted data),
                playdates-joined: (get total-playdates-joined data),
                community-contributions: (get community-contributions data),
                join-date: (get join-date data),
                active: (get active data)
            }
            {
                is-member: false,
                reputation: u0,
                playdates-hosted: u0,
                playdates-joined: u0,
                community-contributions: u0,
                join-date: u0,
                active: false
            }
        )
    )
)

;; Check if user can organize events
(define-read-only (can-organize-events (user principal))
    (match (map-get? community-profiles { owner: user })
        profile (and 
            (get active profile) 
            (>= (get reputation-score profile) COMMUNITY_REPUTATION_THRESHOLD))
        false
    )
)
