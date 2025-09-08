;; title: Gaming Platform - Provably Fair Games on Stacks
;; version:
;; summary:
;; description: A framework for deploying simple games with true asset ownership

;; Define game states
(define-constant STATE_PENDING u0)
(define-constant STATE_ACTIVE u1)
(define-constant STATE_COMPLETED u2)
(define-constant STATE_CANCELLED u3)

;; Define constants for provable fairness
(define-constant MAX_ENTROPY_AGE u144) ;; ~24 hours in blocks
(define-constant GAMES_ADMIN tx-sender)

;; Data variables (must come before maps that reference them)
(define-data-var last-game-id uint u0)

;; Main storage maps (must come before functions that use them)
(define-map games
  { game-id: uint }
  {
    creator: principal,
    block-created: uint,
    state: uint,
    game-type: (string-ascii 20),
    entry-fee: uint,
    current-players: uint,
    max-players: uint,
    prize-pool: uint,
    commit-hash: (buff 32)
  }
)

(define-map game-participants
  { game-id: uint, player: principal }
  {
    joined-at: uint,
    has-claimed: bool
  }
)

(define-map game-assets
  { game-id: uint, asset-id: uint }
  {
    owner: principal,
    token-id: uint,
    metadata-url: (string-utf8 256)
  }
)

(define-map game-results
  { game-id: uint }
  {
    winner: (optional principal),
    random-seed: (buff 32),
    outcome-data: (string-utf8 1024),
    resolved-at: uint
  }
)

;; Private functions
(define-private (generate-next-game-id)
  (let ((next-id (+ (var-get last-game-id) u1)))
    (var-set last-game-id next-id)
    next-id
  )
)

(define-private (is-game-admin)
  (is-eq tx-sender GAMES_ADMIN)
)

(define-private (get-entry-fee (game-id uint))
  (default-to u0 (get entry-fee (map-get? games { game-id: game-id })))
)

(define-private (calculate-prize-pool (game-id uint))
  (match (map-get? games { game-id: game-id })
    game-data 
    (let (
      (entry-fee (get entry-fee game-data))
      (current-players (get current-players game-data))
    )
      (* entry-fee current-players)
    )
    u0 ;; Return 0 if game not found
  )
)

(define-private (verify-commit (seed (buff 32)) (commit-hash (buff 32)))
  (is-eq (sha256 seed) commit-hash)
)

;; Public functions
(define-public (create-game 
  (game-type (string-ascii 20))
  (entry-fee uint)
  (max-players uint)
  (commit-hash (buff 32))
)
  (let (
    (game-id (generate-next-game-id))
  )
    (asserts! (> max-players u1) (err "Game must allow at least 2 players"))
    
    (map-set games
      { game-id: game-id }
      {
        creator: tx-sender,
        block-created: stacks-block-height,
        state: STATE_PENDING,
        game-type: game-type,
        entry-fee: entry-fee,
        current-players: u0,
        max-players: max-players,
        prize-pool: u0,
        commit-hash: commit-hash
      }
    )
    (ok game-id)
  )
)

(define-public (start-game (game-id uint))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
  )
    (asserts! (is-eq (get creator game-data) tx-sender) (err "Only the creator can start the game"))
    (asserts! (is-eq (get state game-data) STATE_PENDING) (err "Game must be in pending state"))
    (asserts! (> (get current-players game-data) u1) (err "Need at least 2 players to start"))
    
    (map-set games
      { game-id: game-id }
      (merge game-data { state: STATE_ACTIVE })
    )
    (ok true)
  )
)

(define-public (cancel-game (game-id uint))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
  )
    (asserts! (or (is-eq (get creator game-data) tx-sender) (is-game-admin)) (err "Unauthorized"))
    (asserts! (is-eq (get state game-data) STATE_PENDING) (err "Can only cancel pending games"))
    
    (map-set games
      { game-id: game-id }
      (merge game-data { state: STATE_CANCELLED })
    )
    (ok true)
  )
)

(define-public (join-game (game-id uint))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
    (entry-fee (get entry-fee game-data))
    (current-players (get current-players game-data))
    (max-players (get max-players game-data))
  )
    (asserts! (is-eq (get state game-data) STATE_PENDING) (err "Game is not accepting players"))
    (asserts! (< current-players max-players) (err "Game is full"))
    (asserts! (is-none (map-get? game-participants { game-id: game-id, player: tx-sender })) (err "Already joined"))
    
    
    
    ;; Update game data
    (map-set games
      { game-id: game-id }
      (if (> entry-fee u0)
        (merge game-data {
          current-players: (+ current-players u1),
          prize-pool: (+ (get prize-pool game-data) entry-fee)
        })
        (merge game-data {
          current-players: (+ current-players u1)
        })
      )
    )
    
    ;; Record participation
    (map-set game-participants
      { game-id: game-id, player: tx-sender }
      { 
        joined-at: stacks-block-height,
        has-claimed: false
      }
    )
    
    (ok true)
  )
)

(define-public (leave-game (game-id uint))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
    (player-data (unwrap! (map-get? game-participants { game-id: game-id, player: tx-sender }) (err "Not a participant")))
    (entry-fee (get entry-fee game-data))
  )
    (asserts! (is-eq (get state game-data) STATE_PENDING) (err "Can only leave pending games"))
    
    
    ;; Update game data
    (map-set games
      { game-id: game-id }
      (if (> entry-fee u0)
        (merge game-data {
          current-players: (- (get current-players game-data) u1),
          prize-pool: (- (get prize-pool game-data) entry-fee)
        })
        (merge game-data {
          current-players: (- (get current-players game-data) u1)
        })
      )
    )
    
    ;; Remove participation record
    (map-delete game-participants { game-id: game-id, player: tx-sender })
    
    (ok true)
  )
)

(define-public (resolve-game (game-id uint) (seed (buff 32)) (outcome-data (string-utf8 1024)) (winner (optional principal)))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
  )
    (asserts! (is-eq (get creator game-data) tx-sender) (err "Only creator can resolve"))
    (asserts! (is-eq (get state game-data) STATE_ACTIVE) (err "Game must be active"))
    (asserts! (verify-commit seed (get commit-hash game-data)) (err "Invalid seed for commit"))
    
    ;; Store result
    (map-set game-results
      { game-id: game-id }
      {
        winner: winner,
        random-seed: seed,
        outcome-data: outcome-data,
        resolved-at: stacks-block-height
      }
    )
    
    ;; Update game state
    (map-set games
      { game-id: game-id }
      (merge game-data { state: STATE_COMPLETED })
    )
    
    (ok true)
  )
)

(define-public (claim-prize (game-id uint))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
    (result-data (unwrap! (map-get? game-results { game-id: game-id }) (err "Game not resolved")))
    (player-data (unwrap! (map-get? game-participants { game-id: game-id, player: tx-sender }) (err "Not a participant")))
    (winner (unwrap! (get winner result-data) (err "No winner declared")))
  )
    (asserts! (is-eq (get state game-data) STATE_COMPLETED) (err "Game not completed"))
    (asserts! (is-eq winner tx-sender) (err "Not the winner"))
    (asserts! (not (get has-claimed player-data)) (err "Already claimed"))
    
    ;; Transfer prize - avoid try! 
    (unwrap! (as-contract (stx-transfer? (get prize-pool game-data) (as-contract tx-sender) tx-sender)) (err "Prize transfer failed"))
    
    ;; Mark as claimed
    (map-set game-participants
      { game-id: game-id, player: tx-sender }
      (merge player-data { has-claimed: true })
    )
    
    (ok true)
  )
)

(define-public (mint-game-asset (game-id uint) (asset-id uint) (token-id uint) (metadata-url (string-utf8 256)))
  (let (
    (game-data (unwrap! (map-get? games { game-id: game-id }) (err "Game not found")))
  )
    (asserts! (is-eq (get creator game-data) tx-sender) (err "Only creator can mint assets"))
    (asserts! (is-none (map-get? game-assets { game-id: game-id, asset-id: asset-id })) (err "Asset ID already exists"))
    
    ;; Store the asset
    (map-set game-assets
      { game-id: game-id, asset-id: asset-id }
      {
        owner: (get creator game-data),
        token-id: token-id,
        metadata-url: metadata-url
      }
    )
    
    (ok true)
  )
)

(define-public (transfer-game-asset (game-id uint) (asset-id uint) (recipient principal))
  (let (
    (asset-data (unwrap! (map-get? game-assets { game-id: game-id, asset-id: asset-id }) (err "Asset not found")))
  )
    (asserts! (is-eq (get owner asset-data) tx-sender) (err "Not the asset owner"))
    
    ;; Transfer the asset
    (map-set game-assets
      { game-id: game-id, asset-id: asset-id }
      (merge asset-data { owner: recipient })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-game-info (game-id uint))
  (map-get? games { game-id: game-id })
)

(define-read-only (get-game-result (game-id uint))
  (map-get? game-results { game-id: game-id })
)

(define-read-only (get-game-asset (game-id uint) (asset-id uint))
  (map-get? game-assets { game-id: game-id, asset-id: asset-id })
)

(define-read-only (get-player-status (game-id uint) (player principal))
  (map-get? game-participants { game-id: game-id, player: player })
)

(define-read-only (get-total-games)
  (var-get last-game-id)
)