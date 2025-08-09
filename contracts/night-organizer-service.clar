;; ===================================
;; GAME NIGHT ORGANIZER CONTRACT
;; ===================================
;; A comprehensive social gaming event coordination system
;; with game selection voting and library management

;; ===================================
;; CONSTANTS & ERROR CODES
;; ===================================

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_GAMES_PER_EVENT u10)
(define-constant MAX_ATTENDEES_PER_EVENT u20)
(define-constant VOTING_DURATION_BLOCKS u144) ;; ~24 hours at 10min blocks

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EVENT_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_REGISTERED (err u102))
(define-constant ERR_NOT_REGISTERED (err u103))
(define-constant ERR_EVENT_FULL (err u104))
(define-constant ERR_VOTING_ENDED (err u105))
(define-constant ERR_VOTING_NOT_STARTED (err u106))
(define-constant ERR_ALREADY_VOTED (err u107))
(define-constant ERR_INVALID_GAME (err u108))
(define-constant ERR_EVENT_ALREADY_STARTED (err u109))
(define-constant ERR_INVALID_DATE (err u110))

;; ===================================
;; DATA STRUCTURES
;; ===================================

;; Event structure
(define-map events
  { event-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    organizer: principal,
    event-date: uint, ;; block height
    location: (string-ascii 200),
    max-attendees: uint,
    current-attendees: uint,
    voting-end-block: uint,
    status: (string-ascii 20), ;; "scheduled", "voting", "completed", "cancelled"
    created-at: uint
  }
)

;; Game library structure
(define-map games
  { game-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    min-players: uint,
    max-players: uint,
    duration-minutes: uint,
    complexity: (string-ascii 20), ;; "light", "medium", "heavy"
    category: (string-ascii 50),
    added-by: principal,
    added-at: uint
  }
)

;; Event-Game associations (games available for an event)
(define-map event-games
  { event-id: uint, game-id: uint }
  { added-by: principal, added-at: uint }
)

;; Event registrations
(define-map event-attendees
  { event-id: uint, attendee: principal }
  {
    registered-at: uint,
    dietary-restrictions: (string-ascii 200),
    snack-contribution: (string-ascii 200)
  }
)

;; Game votes
(define-map game-votes
  { event-id: uint, game-id: uint, voter: principal }
  { voted-at: uint }
)

;; Vote tallies
(define-map vote-counts
  { event-id: uint, game-id: uint }
  { vote-count: uint }
)

;; Snack coordination
(define-map snack-assignments
  { event-id: uint, attendee: principal }
  {
    snack-type: (string-ascii 100),
    quantity: (string-ascii 50),
    confirmed: bool
  }
)

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-event-id uint u1)
(define-data-var next-game-id uint u1)
(define-data-var total-events uint u0)
(define-data-var total-games uint u0)

;; ===================================
;; PRIVATE FUNCTIONS
;; ===================================

(define-private (is-event-organizer (event-id uint) (user principal))
  (match (map-get? events { event-id: event-id })
    event-data (is-eq (get organizer event-data) user)
    false
  )
)

(define-private (is-registered-attendee (event-id uint) (user principal))
  (is-some (map-get? event-attendees { event-id: event-id, attendee: user }))
)

(define-private (increment-vote-count (event-id uint) (game-id uint))
  (let (
    (current-count (default-to u0 (get vote-count (map-get? vote-counts { event-id: event-id, game-id: game-id }))))
  )
    (map-set vote-counts
      { event-id: event-id, game-id: game-id }
      { vote-count: (+ current-count u1) }
    )
  )
)

;; ===================================
;; PUBLIC FUNCTIONS - EVENT MANAGEMENT
;; ===================================

;; Create a new game night event
(define-public (create-event
  (title (string-ascii 100))
  (description (string-ascii 500))
  (event-date uint)
  (location (string-ascii 200))
  (max-attendees uint)
)
  (let (
    (event-id (var-get next-event-id))
    (current-block stacks-block-height)
  )
    ;; Validate event date is in the future
    (asserts! (> event-date current-block) ERR_INVALID_DATE)

    ;; Create the event
    (map-set events
      { event-id: event-id }
      {
        title: title,
        description: description,
        organizer: tx-sender,
        event-date: event-date,
        location: location,
        max-attendees: max-attendees,
        current-attendees: u0,
        voting-end-block: (+ current-block VOTING_DURATION_BLOCKS),
        status: "scheduled",
        created-at: current-block
      }
    )

    ;; Update counters
    (var-set next-event-id (+ event-id u1))
    (var-set total-events (+ (var-get total-events) u1))

    (ok event-id)
  )
)

;; Register for an event
(define-public (register-for-event
  (event-id uint)
  (dietary-restrictions (string-ascii 200))
  (snack-contribution (string-ascii 200))
)
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    (current-attendees (get current-attendees event-data))
  )
    ;; Check if already registered
    (asserts! (not (is-registered-attendee event-id tx-sender)) ERR_ALREADY_REGISTERED)

    ;; Check if event is full
    (asserts! (< current-attendees (get max-attendees event-data)) ERR_EVENT_FULL)

    ;; Register attendee
    (map-set event-attendees
      { event-id: event-id, attendee: tx-sender }
      {
        registered-at: stacks-block-height,
        dietary-restrictions: dietary-restrictions,
        snack-contribution: snack-contribution
      }
    )

    ;; Update attendee count
    (map-set events
      { event-id: event-id }
      (merge event-data { current-attendees: (+ current-attendees u1) })
    )

    (ok true)
  )
)

;; Cancel event registration
(define-public (unregister-from-event (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    (current-attendees (get current-attendees event-data))
  )
    ;; Check if registered
    (asserts! (is-registered-attendee event-id tx-sender) ERR_NOT_REGISTERED)

    ;; Remove registration
    (map-delete event-attendees { event-id: event-id, attendee: tx-sender })
    (map-delete snack-assignments { event-id: event-id, attendee: tx-sender })

    ;; Update attendee count
    (map-set events
      { event-id: event-id }
      (merge event-data { current-attendees: (- current-attendees u1) })
    )

    (ok true)
  )
)

;; ===================================
;; PUBLIC FUNCTIONS - GAME MANAGEMENT
;; ===================================

;; Add a new game to the library
(define-public (add-game
  (name (string-ascii 100))
  (description (string-ascii 300))
  (min-players uint)
  (max-players uint)
  (duration-minutes uint)
  (complexity (string-ascii 20))
  (category (string-ascii 50))
)
  (let (
    (game-id (var-get next-game-id))
  )
    ;; Add game to library
    (map-set games
      { game-id: game-id }
      {
        name: name,
        description: description,
        min-players: min-players,
        max-players: max-players,
        duration-minutes: duration-minutes,
        complexity: complexity,
        category: category,
        added-by: tx-sender,
        added-at: stacks-block-height
      }
    )

    ;; Update counters
    (var-set next-game-id (+ game-id u1))
    (var-set total-games (+ (var-get total-games) u1))

    (ok game-id)
  )
)

;; Add game to event for voting
(define-public (add-game-to-event (event-id uint) (game-id uint))
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    (game-data (unwrap! (map-get? games { game-id: game-id }) ERR_INVALID_GAME))
  )
    ;; Only organizer or registered attendees can add games
    (asserts! (or
      (is-event-organizer event-id tx-sender)
      (is-registered-attendee event-id tx-sender)
    ) ERR_UNAUTHORIZED)

    ;; Check if voting period is still active
    (asserts! (< stacks-block-height (get voting-end-block event-data)) ERR_VOTING_ENDED)

    ;; Add game to event
    (map-set event-games
      { event-id: event-id, game-id: game-id }
      { added-by: tx-sender, added-at: stacks-block-height }
    )

    ;; Initialize vote count
    (map-set vote-counts
      { event-id: event-id, game-id: game-id }
      { vote-count: u0 }
    )

    (ok true)
  )
)

;; ===================================
;; PUBLIC FUNCTIONS - VOTING SYSTEM
;; ===================================

;; Vote for a game
(define-public (vote-for-game (event-id uint) (game-id uint))
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
  )
    ;; Only registered attendees can vote
    (asserts! (is-registered-attendee event-id tx-sender) ERR_NOT_REGISTERED)

    ;; Check if voting period is active
    (asserts! (< stacks-block-height (get voting-end-block event-data)) ERR_VOTING_ENDED)

    ;; Check if game is available for this event
    (asserts! (is-some (map-get? event-games { event-id: event-id, game-id: game-id })) ERR_INVALID_GAME)

    ;; Check if user hasn't voted for this game already
    (asserts! (is-none (map-get? game-votes { event-id: event-id, game-id: game-id, voter: tx-sender })) ERR_ALREADY_VOTED)

    ;; Record vote
    (map-set game-votes
      { event-id: event-id, game-id: game-id, voter: tx-sender }
      { voted-at: stacks-block-height }
    )

    ;; Increment vote count
    (increment-vote-count event-id game-id)

    (ok true)
  )
)

;; ===================================
;; PUBLIC FUNCTIONS - SNACK COORDINATION
;; ===================================

;; Assign snack responsibility
(define-public (assign-snack
  (event-id uint)
  (attendee principal)
  (snack-type (string-ascii 100))
  (quantity (string-ascii 50))
)
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
  )
    ;; Only organizer can assign snacks
    (asserts! (is-event-organizer event-id tx-sender) ERR_UNAUTHORIZED)

    ;; Check if attendee is registered
    (asserts! (is-registered-attendee event-id attendee) ERR_NOT_REGISTERED)

    ;; Assign snack
    (map-set snack-assignments
      { event-id: event-id, attendee: attendee }
      {
        snack-type: snack-type,
        quantity: quantity,
        confirmed: false
      }
    )

    (ok true)
  )
)

;; Confirm snack assignment
(define-public (confirm-snack (event-id uint))
  (let (
    (assignment (unwrap! (map-get? snack-assignments { event-id: event-id, attendee: tx-sender }) ERR_NOT_REGISTERED))
  )
    ;; Update confirmation status
    (map-set snack-assignments
      { event-id: event-id, attendee: tx-sender }
      (merge assignment { confirmed: true })
    )

    (ok true)
  )
)

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

;; Get event details
(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

;; Get game details
(define-read-only (get-game (game-id uint))
  (map-get? games { game-id: game-id })
)

;; Get vote count for a game in an event
(define-read-only (get-vote-count (event-id uint) (game-id uint))
  (default-to u0 (get vote-count (map-get? vote-counts { event-id: event-id, game-id: game-id })))
)

;; Check if user is registered for event
(define-read-only (is-attendee-registered (event-id uint) (attendee principal))
  (is-registered-attendee event-id attendee)
)

;; Get attendee details
(define-read-only (get-attendee-details (event-id uint) (attendee principal))
  (map-get? event-attendees { event-id: event-id, attendee: attendee })
)

;; Get snack assignment
(define-read-only (get-snack-assignment (event-id uint) (attendee principal))
  (map-get? snack-assignments { event-id: event-id, attendee: attendee })
)

;; Get total events count
(define-read-only (get-total-events)
  (var-get total-events)
)

;; Get total games count
(define-read-only (get-total-games)
  (var-get total-games)
)

;; Check if user has voted for a specific game
(define-read-only (has-voted (event-id uint) (game-id uint) (voter principal))
  (is-some (map-get? game-votes { event-id: event-id, game-id: game-id, voter: voter }))
)

;; ===================================
;; ADMIN FUNCTIONS
;; ===================================

;; Update event status (organizer only)
(define-public (update-event-status (event-id uint) (new-status (string-ascii 20)))
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
  )
    ;; Only organizer can update status
    (asserts! (is-event-organizer event-id tx-sender) ERR_UNAUTHORIZED)

    ;; Update status
    (map-set events
      { event-id: event-id }
      (merge event-data { status: new-status })
    )

    (ok true)
  )
)

;; ===================================
;; GAME ANALYTICS CONTRACT
;; ===================================
;; Advanced analytics and recommendations for game selection

;; ===================================
;; ANALYTICS DATA STRUCTURES
;; ===================================

;; Game popularity tracking
(define-map game-popularity
  { game-id: uint }
  {
    total-votes: uint,
    events-featured: uint,
    average-rating: uint,
    last-played: uint
  }
)

;; Player preferences
(define-map player-preferences
  { player: principal }
  {
    favorite-complexity: (string-ascii 20),
    favorite-category: (string-ascii 50),
    preferred-duration: uint,
    games-played: uint
  }
)

;; Event success metrics
(define-map event-metrics
  { event-id: uint }
  {
    games-played: uint,
    satisfaction-score: uint,
    total-participants: uint,
    duration-actual: uint
  }
)

;; Game compatibility matrix
(define-map game-compatibility
  { game1-id: uint, game2-id: uint }
  { compatibility-score: uint }
)

;; ===================================
;; ANALYTICS FUNCTIONS
;; ===================================

;; Update game popularity after event
(define-public (update-game-stats (game-id uint) (event-id uint) (was-played bool))
  (let (
    (current-stats (default-to
      { total-votes: u0, events-featured: u0, average-rating: u0, last-played: u0 }
      (map-get? game-popularity { game-id: game-id })
    ))
    (vote-count (get-vote-count event-id game-id))
  )
    ;; Only event organizer can update stats
    (asserts! (is-event-organizer event-id tx-sender) ERR_UNAUTHORIZED)

    ;; Update popularity metrics
    (map-set game-popularity
      { game-id: game-id }
      {
        total-votes: (+ (get total-votes current-stats) vote-count),
        events-featured: (+ (get events-featured current-stats) u1),
        average-rating: (get average-rating current-stats), ;; Could be updated with ratings
        last-played: (if was-played stacks-block-height (get last-played current-stats))
      }
    )

    (ok true)
  )
)

;; Get game recommendations based on event parameters
(define-read-only (get-game-recommendations (attendee-count uint) (duration-limit uint))
  (let (
    ;; Simple recommendation logic based on player count and duration
    (recommended-games (list))
  )
    ;; Return basic recommendation structure
    (ok {
      recommended-count: u3,
      criteria: "player-count-duration-match",
      suggestion: "Check games with appropriate player counts"
    })
  )
)

;; Calculate event compatibility score
(define-read-only (calculate-event-score (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    (attendee-count (get current-attendees event-data))
  )
    ;; Simple scoring based on attendance and voting activity
    (ok {
      attendance-score: (* attendee-count u10),
      voting-activity: u50, ;; Placeholder
      overall-score: (* attendee-count u60)
    })
  )
)

;; Update player preferences based on voting history
(define-public (update-player-preferences (complexity (string-ascii 20)) (category (string-ascii 50)))
  (let (
    (current-prefs (default-to
      { favorite-complexity: "medium", favorite-category: "strategy", preferred-duration: u60, games-played: u0 }
      (map-get? player-preferences { player: tx-sender })
    ))
  )
    ;; Update preferences
    (map-set player-preferences
      { player: tx-sender }
      {
        favorite-complexity: complexity,
        favorite-category: category,
        preferred-duration: (get preferred-duration current-prefs),
        games-played: (+ (get games-played current-prefs) u1)
      }
    )

    (ok true)
  )
)

;; ===================================
;; ANALYTICS READ-ONLY FUNCTIONS
;; ===================================

;; Get game popularity stats
(define-read-only (get-game-popularity (game-id uint))
  (map-get? game-popularity { game-id: game-id })
)

;; Get player preferences
(define-read-only (get-player-preferences (player principal))
  (map-get? player-preferences { player: player })
)

;; Get event metrics
(define-read-only (get-event-metrics (event-id uint))
  (map-get? event-metrics { event-id: event-id })
)

;; Get top voted games for an event
(define-read-only (get-top-games-for-event (event-id uint))
  ;; Simplified return - in practice would sort by vote count
  (ok {
    top-game-id: u1,
    second-game-id: u2,
    third-game-id: u3
  })
)
