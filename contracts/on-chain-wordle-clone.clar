(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_GAME_NOT_FOUND (err u101))
(define-constant ERR_GAME_ALREADY_EXISTS (err u102))
(define-constant ERR_GAME_FINISHED (err u103))
(define-constant ERR_INVALID_GUESS (err u104))
(define-constant ERR_MAX_ATTEMPTS_REACHED (err u105))
(define-constant ERR_INVALID_WORD_LENGTH (err u106))

(define-constant MAX_ATTEMPTS u6)
(define-constant WORD_LENGTH u5)

(define-data-var game-counter uint u0)

(define-map games
  { game-id: uint }
  {
    player: principal,
    target-word: (string-ascii 5),
    guesses: (list 6 (string-ascii 5)),
    results: (list 6 (string-ascii 5)),
    attempts: uint,
    is-won: bool,
    is-finished: bool,
    created-at: uint
  }
)

(define-map player-games
  { player: principal }
  { current-game-id: (optional uint) }
)

(define-read-only (get-game (game-id uint))
  (map-get? games { game-id: game-id })
)

(define-read-only (get-player-current-game (player principal))
  (map-get? player-games { player: player })
)

(define-read-only (get-game-counter)
  (var-get game-counter)
)

(define-private (is-valid-word (word (string-ascii 5)))
  (is-eq (len word) WORD_LENGTH)
)

(define-private (char-at (word (string-ascii 5)) (index uint))
  (unwrap-panic (element-at word index))
)

(define-private (compare-chars (guess-char (string-ascii 1)) (target-char (string-ascii 1)) (target-word (string-ascii 5)) (position uint))
  (if (is-eq guess-char target-char)
    "G"
    (if (is-some (index-of target-word guess-char))
      "Y"
      "B"
    )
  )
)

(define-private (evaluate-guess (guess (string-ascii 5)) (target (string-ascii 5)))
  (let
    (
      (char0 (unwrap-panic (element-at guess u0)))
      (char1 (unwrap-panic (element-at guess u1)))
      (char2 (unwrap-panic (element-at guess u2)))
      (char3 (unwrap-panic (element-at guess u3)))
      (char4 (unwrap-panic (element-at guess u4)))
      (target0 (unwrap-panic (element-at target u0)))
      (target1 (unwrap-panic (element-at target u1)))
      (target2 (unwrap-panic (element-at target u2)))
      (target3 (unwrap-panic (element-at target u3)))
      (target4 (unwrap-panic (element-at target u4)))
    )
    (concat
      (concat
        (concat
          (concat
            (compare-chars char0 target0 target u0)
            (compare-chars char1 target1 target u1)
          )
          (compare-chars char2 target2 target u2)
        )
        (compare-chars char3 target3 target u3)
      )
      (compare-chars char4 target4 target u4)
    )
  )
)

(define-private (is-winning-result (result (string-ascii 5)))
  (is-eq result "GGGGG")
)

(define-public (start-new-game (target-word (string-ascii 5)))
  (let
    (
      (player tx-sender)
      (new-game-id (+ (var-get game-counter) u1))
      (current-game (get current-game-id (default-to { current-game-id: none } (map-get? player-games { player: player }))))
    )
    (asserts! (is-valid-word target-word) ERR_INVALID_WORD_LENGTH)
    (asserts! (is-none current-game) ERR_GAME_ALREADY_EXISTS)
    (map-set games
      { game-id: new-game-id }
      {
        player: player,
        target-word: target-word,
        guesses: (list),
        results: (list),
        attempts: u0,
        is-won: false,
        is-finished: false,
        created-at: stacks-block-height
      }
    )
    (map-set player-games
      { player: player }
      { current-game-id: (some new-game-id) }
    )
    (var-set game-counter new-game-id)
    (ok new-game-id)
  )
)

(define-public (make-guess (game-id uint) (guess (string-ascii 5)))
  (let
    (
      (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
      (player tx-sender)
      (target-word (get target-word game))
      (current-guesses (get guesses game))
      (current-results (get results game))
      (current-attempts (get attempts game))
      (result (evaluate-guess guess target-word))
      (is-correct (is-winning-result result))
      (new-attempts (+ current-attempts u1))
      (is-game-finished (or is-correct (>= new-attempts MAX_ATTEMPTS)))
    )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (asserts! (is-valid-word guess) ERR_INVALID_WORD_LENGTH)
    (asserts! (< current-attempts MAX_ATTEMPTS) ERR_MAX_ATTEMPTS_REACHED)
    (map-set games
      { game-id: game-id }
      (merge game {
        guesses: (unwrap-panic (as-max-len? (append current-guesses guess) u6)),
        results: (unwrap-panic (as-max-len? (append current-results result) u6)),
        attempts: new-attempts,
        is-won: is-correct,
        is-finished: is-game-finished
      })
    )
    (if is-game-finished
      (map-delete player-games { player: player })
      true
    )
    (ok {
      guess: guess,
      result: result,
      is-correct: is-correct,
      attempts: new-attempts,
      is-finished: is-game-finished
    })
  )
)

(define-public (abandon-game (game-id uint))
  (let
    (
      (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
      (player tx-sender)
    )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (map-set games
      { game-id: game-id }
      (merge game {
        is-finished: true
      })
    )
    (map-delete player-games { player: player })
    (ok true)
  )
)

(define-read-only (get-game-stats (game-id uint))
  (match (map-get? games { game-id: game-id })
    game (ok {
      player: (get player game),
      attempts: (get attempts game),
      is-won: (get is-won game),
      is-finished: (get is-finished game),
      guesses: (get guesses game),
      results: (get results game),
      created-at: (get created-at game)
    })
    ERR_GAME_NOT_FOUND
  )
)

(define-read-only (get-game-history (player principal))
  (get current-game-id (default-to { current-game-id: none } (map-get? player-games { player: player })))
)