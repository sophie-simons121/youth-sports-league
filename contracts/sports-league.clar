;; Youth Sports League Smart Contract
;; A comprehensive system for managing community youth sports leagues
;; including team registration, schedule management, referee assignment, and parent communication

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1001))
(define-constant ERR_TEAM_NOT_FOUND (err u1002))
(define-constant ERR_GAME_NOT_FOUND (err u1003))
(define-constant ERR_INVALID_DATA (err u1004))
(define-constant ERR_ALREADY_EXISTS (err u1005))
(define-constant ERR_INSUFFICIENT_FUNDS (err u1006))
(define-constant MAX_PLAYERS_PER_TEAM u15)
(define-constant REGISTRATION_FEE u100000) ;; 100 STX in microSTX

;; Data structures
(define-map Teams
  { team-id: uint }
  {
    team-name: (string-ascii 64),
    coach: principal,
    players: (list 15 principal),
    age-group: (string-ascii 16),
    registration-paid: bool,
    created-at: uint
  }
)

(define-map Games
  { game-id: uint }
  {
    home-team: uint,
    away-team: uint,
    scheduled-time: uint,
    location: (string-ascii 64),
    referee: (optional principal),
    status: (string-ascii 16), ;; "scheduled", "completed", "cancelled"
    home-score: (optional uint),
    away-score: (optional uint)
  }
)

(define-map Communications
  { message-id: uint }
  {
    from: principal,
    to-team: (optional uint),
    message: (string-ascii 256),
    timestamp: uint,
    message-type: (string-ascii 32) ;; "general", "game-update", "urgent"
  }
)

;; Sequence counters
(define-data-var next-team-id uint u1)
(define-data-var next-game-id uint u1)
(define-data-var next-message-id uint u1)

;; League management
(define-data-var league-admin principal CONTRACT_OWNER)
(define-data-var registration-open bool true)
(define-data-var season-active bool true)

;; Private functions
(define-private (is-admin (user principal))
  (is-eq user (var-get league-admin))
)

(define-private (is-team-coach (team-id uint) (user principal))
  (match (map-get? Teams { team-id: team-id })
    team (is-eq user (get coach team))
    false
  )
)

(define-private (validate-team-name (name (string-ascii 64)))
  (and (> (len name) u0) (<= (len name) u64))
)

(define-private (validate-age-group (age-group (string-ascii 16)))
  (or 
    (is-eq age-group "U8")
    (is-eq age-group "U10")
    (is-eq age-group "U12")
    (is-eq age-group "U14")
    (is-eq age-group "U16")
  )
)

;; Public functions - Team Management
(define-public (register-team (team-name (string-ascii 64)) (age-group (string-ascii 16)))
  (let (
    (team-id (var-get next-team-id))
  )
    (asserts! (var-get registration-open) ERR_UNAUTHORIZED)
    (asserts! (validate-team-name team-name) ERR_INVALID_DATA)
    (asserts! (validate-age-group age-group) ERR_INVALID_DATA)
    
    ;; Transfer registration fee
    (try! (stx-transfer? REGISTRATION_FEE tx-sender (var-get league-admin)))
    
    ;; Create team record
    (map-set Teams
      { team-id: team-id }
      {
        team-name: team-name,
        coach: tx-sender,
        players: (list),
        age-group: age-group,
        registration-paid: true,
        created-at: stacks-block-height
      }
    )
    
    ;; Increment team ID counter
    (var-set next-team-id (+ team-id u1))
    
    (ok team-id)
  )
)

(define-public (add-player (team-id uint) (player principal))
  (let (
    (team (unwrap! (map-get? Teams { team-id: team-id }) ERR_TEAM_NOT_FOUND))
    (current-players (get players team))
  )
    (asserts! (is-team-coach team-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (< (len current-players) MAX_PLAYERS_PER_TEAM) ERR_INVALID_DATA)
    
    (map-set Teams
      { team-id: team-id }
      (merge team { players: (unwrap! (as-max-len? (append current-players player) u15) ERR_INVALID_DATA) })
    )
    
    (ok true)
  )
)

;; Public functions - Game Management
(define-public (schedule-game (home-team uint) (away-team uint) (scheduled-time uint) (location (string-ascii 64)))
  (let (
    (game-id (var-get next-game-id))
  )
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? Teams { team-id: home-team })) ERR_TEAM_NOT_FOUND)
    (asserts! (is-some (map-get? Teams { team-id: away-team })) ERR_TEAM_NOT_FOUND)
    (asserts! (not (is-eq home-team away-team)) ERR_INVALID_DATA)
    
    (map-set Games
      { game-id: game-id }
      {
        home-team: home-team,
        away-team: away-team,
        scheduled-time: scheduled-time,
        location: location,
        referee: none,
        status: "scheduled",
        home-score: none,
        away-score: none
      }
    )
    
    (var-set next-game-id (+ game-id u1))
    
    (ok game-id)
  )
)

(define-public (assign-referee (game-id uint) (referee principal))
  (let (
    (game (unwrap! (map-get? Games { game-id: game-id }) ERR_GAME_NOT_FOUND))
  )
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status game) "scheduled") ERR_INVALID_DATA)
    
    (map-set Games
      { game-id: game-id }
      (merge game { referee: (some referee) })
    )
    
    (ok true)
  )
)

(define-public (update-score (game-id uint) (home-score uint) (away-score uint))
  (let (
    (game (unwrap! (map-get? Games { game-id: game-id }) ERR_GAME_NOT_FOUND))
  )
    (asserts! 
      (or 
        (is-admin tx-sender)
        (is-eq (some tx-sender) (get referee game))
      )
      ERR_UNAUTHORIZED
    )
    
    (map-set Games
      { game-id: game-id }
      (merge game {
        home-score: (some home-score),
        away-score: (some away-score),
        status: "completed"
      })
    )
    
    (ok true)
  )
)

;; Public functions - Communication
(define-public (send-message (to-team (optional uint)) (message (string-ascii 256)) (message-type (string-ascii 32)))
  (let (
    (message-id (var-get next-message-id))
  )
    (asserts! (> (len message) u0) ERR_INVALID_DATA)
    
    ;; If sending to specific team, verify sender is coach or admin
    (asserts!
      (match to-team
        team (or (is-admin tx-sender) (is-team-coach team tx-sender))
        true ;; General messages can be sent by anyone
      )
      ERR_UNAUTHORIZED
    )
    
    (map-set Communications
      { message-id: message-id }
      {
        from: tx-sender,
        to-team: to-team,
        message: message,
        timestamp: stacks-block-height,
        message-type: message-type
      }
    )
    
    (var-set next-message-id (+ message-id u1))
    
    (ok message-id)
  )
)

;; Admin functions
(define-public (toggle-registration)
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (var-set registration-open (not (var-get registration-open)))
    (ok (var-get registration-open))
  )
)

(define-public (toggle-season)
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (var-set season-active (not (var-get season-active)))
    (ok (var-get season-active))
  )
)

(define-public (transfer-admin (new-admin principal))
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (var-set league-admin new-admin)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-team (team-id uint))
  (map-get? Teams { team-id: team-id })
)

(define-read-only (get-game (game-id uint))
  (map-get? Games { game-id: game-id })
)

(define-read-only (get-message (message-id uint))
  (map-get? Communications { message-id: message-id })
)

(define-read-only (get-league-info)
  {
    admin: (var-get league-admin),
    registration-open: (var-get registration-open),
    season-active: (var-get season-active),
    registration-fee: REGISTRATION_FEE,
    next-team-id: (var-get next-team-id),
    next-game-id: (var-get next-game-id)
  }
)

