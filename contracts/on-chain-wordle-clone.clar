(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_GAME_NOT_FOUND (err u101))
(define-constant ERR_GAME_ALREADY_EXISTS (err u102))
(define-constant ERR_GAME_FINISHED (err u103))
(define-constant ERR_INVALID_GUESS (err u104))
(define-constant ERR_MAX_ATTEMPTS_REACHED (err u105))
(define-constant ERR_INVALID_WORD_LENGTH (err u106))
(define-constant ERR_DAILY_CHALLENGE_NOT_SET (err u107))
(define-constant ERR_DAILY_CHALLENGE_ALREADY_PLAYED (err u108))
(define-constant ERR_DAILY_CHALLENGE_EXPIRED (err u109))
(define-constant ERR_TOURNAMENT_NOT_FOUND (err u110))
(define-constant ERR_TOURNAMENT_NOT_OPEN (err u111))
(define-constant ERR_TOURNAMENT_FULL (err u112))
(define-constant ERR_NOT_REGISTERED (err u113))
(define-constant ERR_TOURNAMENT_IN_PROGRESS (err u114))
(define-constant ERR_MATCH_NOT_FOUND (err u115))
(define-constant ERR_NOT_YOUR_TURN (err u116))
(define-constant ERR_INSUFFICIENT_POWERUPS (err u117))
(define-constant ERR_POWERUP_ALREADY_USED (err u118))
(define-constant ERR_INVALID_POWERUP_TYPE (err u119))
(define-constant ERR_WORD_NOT_ALLOWED (err u120))

(define-constant MAX_ATTEMPTS u6)
(define-constant WORD_LENGTH u5)

(define-data-var dictionary-count uint u0)

(define-map valid-words
  { word: (string-ascii 5) }
  { allowed: bool }
)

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
  (and (is-eq (len word) WORD_LENGTH) (is-some (map-get? valid-words { word: word })))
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

(define-read-only (dictionary-is-allowed (word (string-ascii 5)))
  (ok (is-some (map-get? valid-words { word: word })))
)

(define-read-only (get-dictionary-count)
  (var-get dictionary-count)
)

(define-public (dictionary-allow-word (word (string-ascii 5)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (len word) WORD_LENGTH) ERR_INVALID_WORD_LENGTH)
    (let ((existing (map-get? valid-words { word: word })))
      (if (is-none existing)
        (var-set dictionary-count (+ (var-get dictionary-count) u1))
        true
      )
    )
    (map-set valid-words { word: word } { allowed: true })
    (ok true)
  )
)

(define-public (dictionary-revoke-word (word (string-ascii 5)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (len word) WORD_LENGTH) ERR_INVALID_WORD_LENGTH)
    (let ((existing (map-get? valid-words { word: word })))
      (if (is-some existing)
        (begin
          (map-delete valid-words { word: word })
          (var-set dictionary-count (- (var-get dictionary-count) u1))
        )
        true
      )
    )
    (ok true)
  )
)


(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PLAYER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-SCORE (err u102))

(define-data-var contract-owner principal tx-sender)

(define-map player-stats principal {
  games-played: uint,
  games-won: uint,
  total-guesses: uint,
  best-score: uint,
  current-streak: uint,
  max-streak: uint,
  total-score: uint,
  last-played: uint
})

(define-map achievements principal (list 20 (string-ascii 50)))

(define-map leaderboard-by-wins uint {
  player: principal,
  wins: uint,
  score: uint
})

(define-map leaderboard-by-streak uint {
  player: principal,
  streak: uint,
  score: uint
})

(define-data-var total-players uint u0)
(define-data-var leaderboard-size uint u100)

(define-data-var current-daily-challenge uint u0)
(define-data-var daily-challenge-word (string-ascii 5) "")
(define-data-var daily-challenge-date uint u0)

(define-map daily-challenge-attempts
  { player: principal, challenge-id: uint }
  {
    guesses: (list 6 (string-ascii 5)),
    results: (list 6 (string-ascii 5)),
    attempts: uint,
    is-won: bool,
    score: uint,
    completed-at: uint
  }
)

(define-map daily-player-stats principal {
  daily-games-played: uint,
  daily-games-won: uint,
  daily-current-streak: uint,
  daily-max-streak: uint,
  daily-total-score: uint,
  last-daily-played: uint
})

(define-map daily-leaderboard uint {
  player: principal,
  score: uint,
  attempts: uint,
  completed-at: uint
})

(define-data-var tournament-counter uint u0)

(define-map tournaments
  { tournament-id: uint }
  {
    name: (string-ascii 50),
    max-participants: uint,
    current-participants: uint,
    entry-fee: uint,
    prize-pool: uint,
    status: (string-ascii 20),
    current-round: uint,
    winner: (optional principal),
    created-by: principal,
    start-time: uint,
    end-time: uint
  }
)

(define-map tournament-participants
  { tournament-id: uint, player: principal }
  {
    seed: uint,
    current-round: uint,
    is-eliminated: bool,
    total-score: uint,
    matches-won: uint
  }
)

(define-map tournament-matches
  { tournament-id: uint, round: uint, match-id: uint }
  {
    player1: principal,
    player2: principal,
    word: (string-ascii 5),
    player1-score: uint,
    player2-score: uint,
    player1-attempts: uint,
    player2-attempts: uint,
    winner: (optional principal),
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map player-tournament-games
  { tournament-id: uint, round: uint, match-id: uint, player: principal }
  {
    guesses: (list 6 (string-ascii 5)),
    results: (list 6 (string-ascii 5)),
    attempts: uint,
    is-complete: bool,
    score: uint,
    completed-at: uint
  }
)

(define-map player-powerups principal {
  reveal-letter: uint,
  eliminate-letters: uint,
  extra-attempt: uint,
  double-score: uint,
  total-earned: uint,
  total-used: uint
})

(define-map game-powerups-used
  { game-id: uint }
  {
    reveal-used: bool,
    eliminate-used: bool,
    extra-used: bool,
    double-used: bool,
    revealed-positions: (list 5 uint)
  }
)

(define-data-var powerup-prices {
  reveal-letter: uint,
  eliminate-letters: uint,
  extra-attempt: uint,
  double-score: uint
} {
  reveal-letter: u10,
  eliminate-letters: u15,
  extra-attempt: u20,
  double-score: u25
})

(define-public (update-player-stats (player principal) (won bool) (guesses uint))
  (begin
    (let (
      (current-stats (default-to 
        {games-played: u0, games-won: u0, total-guesses: u0, best-score: u6, current-streak: u0, max-streak: u0, total-score: u0, last-played: u0}
        (map-get? player-stats player)))
      (new-games-played (+ (get games-played current-stats) u1))
      (new-games-won (if won (+ (get games-won current-stats) u1) (get games-won current-stats)))
      (new-total-guesses (+ (get total-guesses current-stats) guesses))
      (new-current-streak (if won (+ (get current-streak current-stats) u1) u0))
      (new-max-streak (if (> new-current-streak (get max-streak current-stats)) new-current-streak (get max-streak current-stats)))
      (new-best-score (if (and won (< guesses (get best-score current-stats))) guesses (get best-score current-stats)))
      (score-for-game (if won (- u7 guesses) u0))
      (new-total-score (+ (get total-score current-stats) score-for-game))
    )
      (if (is-eq (get games-played current-stats) u0)
        (var-set total-players (+ (var-get total-players) u1))
        true)
      
      (map-set player-stats player {
        games-played: new-games-played,
        games-won: new-games-won,
        total-guesses: new-total-guesses,
        best-score: new-best-score,
        current-streak: new-current-streak,
        max-streak: new-max-streak,
        total-score: new-total-score,
        last-played: stacks-block-height
      })
      
      (unwrap! (update-leaderboards player new-games-won new-current-streak new-total-score) (err u1))
      (unwrap! (check-and-award-achievements player) (err u1))
      (ok true)
    )
  )
)

(define-private (update-leaderboards (player principal) (wins uint) (streak uint) (score uint))
  (begin
    (update-wins-leaderboard player wins score)
    (update-streak-leaderboard player streak score)
    (ok true)
  )
)

(define-private (update-wins-leaderboard (player principal) (wins uint) (score uint))
  (let ((rank (get current-rank (get-wins-rank wins))))
    (if (< rank (var-get leaderboard-size))
      (map-set leaderboard-by-wins rank {player: player, wins: wins, score: score})
      false)
  )
)

(define-private (update-streak-leaderboard (player principal) (streak uint) (score uint))
  (let ((rank (get current-rank (get-streak-rank streak))))
    (if (< rank (var-get leaderboard-size))
      (map-set leaderboard-by-streak rank {player: player, streak: streak, score: score})
      false)
  )
)

(define-private (get-wins-rank (wins uint))
  (fold check-wins-rank (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) {target-wins: wins, current-rank: u0})
)

(define-private (get-streak-rank (streak uint))
  (fold check-streak-rank (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) {target-streak: streak, current-rank: u0})
)

(define-private (check-wins-rank (rank uint) (data {target-wins: uint, current-rank: uint}))
  (let ((entry (map-get? leaderboard-by-wins rank)))
    (if (is-none entry)
      {target-wins: (get target-wins data), current-rank: rank}
      (if (> (get target-wins data) (get wins (unwrap-panic entry)))
        {target-wins: (get target-wins data), current-rank: rank}
        data)
    )
  )
)

(define-private (check-streak-rank (rank uint) (data {target-streak: uint, current-rank: uint}))
  (let ((entry (map-get? leaderboard-by-streak rank)))
    (if (is-none entry)
      {target-streak: (get target-streak data), current-rank: rank}
      (if (> (get target-streak data) (get streak (unwrap-panic entry)))
        {target-streak: (get target-streak data), current-rank: rank}
        data)
    )
  )
)

(define-private (check-and-award-achievements (player principal))
  (let (
    (stats (unwrap! (map-get? player-stats player) ERR-PLAYER-NOT-FOUND))
    (current-achievements (default-to (list) (map-get? achievements player)))
  )
    (let (
      (new-achievements (fold check-achievement 
        (list 
          {condition: (>= (get games-won stats) u1), achievement: "First Win"}
          {condition: (>= (get games-won stats) u10), achievement: "Veteran Player"}
          {condition: (>= (get games-won stats) u50), achievement: "Word Master"}
          {condition: (>= (get current-streak stats) u5), achievement: "Hot Streak"}
          {condition: (>= (get current-streak stats) u10), achievement: "Unstoppable"}
          {condition: (is-eq (get best-score stats) u1), achievement: "One Shot Wonder"}
          {condition: (>= (get games-played stats) u100), achievement: "Dedicated Player"}
        )
        {player: player, achievements: current-achievements}
      ))
    )
      (map-set achievements player (get achievements new-achievements))
      (ok true)
    )
  )
)

(define-private (check-achievement (achievement-data {condition: bool, achievement: (string-ascii 50)}) 
                                  (acc {player: principal, achievements: (list 20 (string-ascii 50))}))
  (if (and (get condition achievement-data) 
           (is-none (index-of (get achievements acc) (get achievement achievement-data))))
    {
      player: (get player acc),
      achievements: (unwrap-panic (as-max-len? (append (get achievements acc) (get achievement achievement-data)) u20))
    }
    acc
  )
)

(define-read-only (get-player-stats (player principal))
  (map-get? player-stats player)
)

(define-read-only (get-player-achievements (player principal))
  (map-get? achievements player)
)

(define-read-only (get-leaderboard-wins (limit uint))
  (map get-wins-entry (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9))
)

(define-read-only (get-leaderboard-streaks (limit uint))
  (map get-streak-entry (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9))
)

(define-private (get-wins-entry (rank uint))
  (map-get? leaderboard-by-wins rank)
)

(define-private (get-streak-entry (rank uint))
  (map-get? leaderboard-by-streak rank)
)

(define-read-only (get-total-players)
  (var-get total-players)
)

(define-read-only (get-player-rank-by-wins (player principal))
  (let ((stats (map-get? player-stats player)))
    (if (is-some stats)
      (some (get-wins-rank (get games-won (unwrap-panic stats))))
      none
    )
  )
)

(define-read-only (get-player-rank-by-streak (player principal))
  (let ((stats (map-get? player-stats player)))
    (if (is-some stats)
      (some (get-streak-rank (get max-streak (unwrap-panic stats))))
      none
    )
  )
)

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

(define-public (set-daily-challenge (word (string-ascii 5)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-word word) ERR_INVALID_WORD_LENGTH)
    (let ((new-challenge-id (+ (var-get current-daily-challenge) u1)))
      (var-set current-daily-challenge new-challenge-id)
      (var-set daily-challenge-word word)
      (var-set daily-challenge-date stacks-block-height)
      (ok new-challenge-id)
    )
  )
)

(define-public (attempt-daily-challenge (guess (string-ascii 5)))
  (let (
    (player tx-sender)
    (challenge-id (var-get current-daily-challenge))
    (target-word (var-get daily-challenge-word))
    (existing-attempt (map-get? daily-challenge-attempts { player: player, challenge-id: challenge-id }))
  )
    (asserts! (> challenge-id u0) ERR_DAILY_CHALLENGE_NOT_SET)
    (asserts! (> (len target-word) u0) ERR_DAILY_CHALLENGE_NOT_SET)
    (asserts! (is-none existing-attempt) ERR_DAILY_CHALLENGE_ALREADY_PLAYED)
    (asserts! (is-valid-word guess) ERR_INVALID_WORD_LENGTH)
    (let (
      (result (evaluate-guess guess target-word))
      (is-correct (is-winning-result result))
      (score (if is-correct (- u7 u1) u0))
    )
      (map-set daily-challenge-attempts
        { player: player, challenge-id: challenge-id }
        {
          guesses: (list guess),
          results: (list result),
          attempts: u1,
          is-won: is-correct,
          score: score,
          completed-at: stacks-block-height
        }
      )
      (unwrap! (update-daily-player-stats player is-correct score) (err u1))
      (unwrap! (update-daily-leaderboard player score u1) (err u1))
      (ok {
        guess: guess,
        result: result,
        is-correct: is-correct,
        score: score
      })
    )
  )
)

(define-public (continue-daily-challenge (guess (string-ascii 5)))
  (let (
    (player tx-sender)
    (challenge-id (var-get current-daily-challenge))
    (target-word (var-get daily-challenge-word))
    (current-attempt (unwrap! (map-get? daily-challenge-attempts { player: player, challenge-id: challenge-id }) ERR_GAME_NOT_FOUND))
    (current-guesses (get guesses current-attempt))
    (current-results (get results current-attempt))
    (current-attempts (get attempts current-attempt))
  )
    (asserts! (> challenge-id u0) ERR_DAILY_CHALLENGE_NOT_SET)
    (asserts! (< current-attempts MAX_ATTEMPTS) ERR_MAX_ATTEMPTS_REACHED)
    (asserts! (not (get is-won current-attempt)) ERR_GAME_FINISHED)
    (asserts! (is-valid-word guess) ERR_INVALID_WORD_LENGTH)
    (let (
      (result (evaluate-guess guess target-word))
      (is-correct (is-winning-result result))
      (new-attempts (+ current-attempts u1))
      (is-game-finished (or is-correct (>= new-attempts MAX_ATTEMPTS)))
      (score (if is-correct (- u7 new-attempts) u0))
    )
      (map-set daily-challenge-attempts
        { player: player, challenge-id: challenge-id }
        (merge current-attempt {
          guesses: (unwrap-panic (as-max-len? (append current-guesses guess) u6)),
          results: (unwrap-panic (as-max-len? (append current-results result) u6)),
          attempts: new-attempts,
          is-won: is-correct,
          score: score
        })
      )
      (if is-game-finished
        (begin
          (unwrap! (update-daily-player-stats player is-correct score) (err u1))
          (unwrap! (update-daily-leaderboard player score new-attempts) (err u1))
          true
        )
        true
      )
      (ok {
        guess: guess,
        result: result,
        is-correct: is-correct,
        attempts: new-attempts,
        is-finished: is-game-finished,
        score: score
      })
    )
  )
)

(define-private (update-daily-player-stats (player principal) (won bool) (score uint))
  (let (
    (current-stats (default-to 
      {daily-games-played: u0, daily-games-won: u0, daily-current-streak: u0, daily-max-streak: u0, daily-total-score: u0, last-daily-played: u0}
      (map-get? daily-player-stats player)))
    (new-games-played (+ (get daily-games-played current-stats) u1))
    (new-games-won (if won (+ (get daily-games-won current-stats) u1) (get daily-games-won current-stats)))
    (new-current-streak (if won (+ (get daily-current-streak current-stats) u1) u0))
    (new-max-streak (if (> new-current-streak (get daily-max-streak current-stats)) new-current-streak (get daily-max-streak current-stats)))
    (new-total-score (+ (get daily-total-score current-stats) score))
  )
    (map-set daily-player-stats player {
      daily-games-played: new-games-played,
      daily-games-won: new-games-won,
      daily-current-streak: new-current-streak,
      daily-max-streak: new-max-streak,
      daily-total-score: new-total-score,
      last-daily-played: stacks-block-height
    })
    (ok true)
  )
)

(define-private (update-daily-leaderboard (player principal) (score uint) (attempts uint))
  (let ((rank (get current-rank (get-daily-rank score attempts))))
    (if (< rank (var-get leaderboard-size))
      (map-set daily-leaderboard rank {
        player: player,
        score: score,
        attempts: attempts,
        completed-at: stacks-block-height
      })
      false
    )
    (ok true)
  )
)

(define-private (get-daily-rank (score uint) (attempts uint))
  (fold check-daily-rank (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) {target-score: score, target-attempts: attempts, current-rank: u0})
)

(define-private (check-daily-rank (rank uint) (data {target-score: uint, target-attempts: uint, current-rank: uint}))
  (let ((entry (map-get? daily-leaderboard rank)))
    (if (is-none entry)
      {target-score: (get target-score data), target-attempts: (get target-attempts data), current-rank: rank}
      (let ((entry-score (get score (unwrap-panic entry)))
            (entry-attempts (get attempts (unwrap-panic entry))))
        (if (or (> (get target-score data) entry-score)
                (and (is-eq (get target-score data) entry-score) (< (get target-attempts data) entry-attempts)))
          {target-score: (get target-score data), target-attempts: (get target-attempts data), current-rank: rank}
          data)
      )
    )
  )
)

(define-read-only (get-current-daily-challenge)
  (ok {
    challenge-id: (var-get current-daily-challenge),
    word-length: WORD_LENGTH,
    max-attempts: MAX_ATTEMPTS,
    date: (var-get daily-challenge-date)
  })
)

(define-read-only (get-daily-challenge-attempt (player principal) (challenge-id uint))
  (map-get? daily-challenge-attempts { player: player, challenge-id: challenge-id })
)

(define-read-only (get-daily-player-stats (player principal))
  (map-get? daily-player-stats player)
)

(define-read-only (get-daily-leaderboard (limit uint))
  (map get-daily-entry (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9))
)

(define-private (get-daily-entry (rank uint))
  (map-get? daily-leaderboard rank)
)

(define-read-only (get-daily-challenge-stats (challenge-id uint))
  (let ((total-attempts (fold count-daily-attempts (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) {challenge-id: challenge-id, count: u0})))
    (ok {
      challenge-id: challenge-id,
      total-participants: (get count total-attempts),
      completion-rate: (if (> (get count total-attempts) u0) (/ (* (get count total-attempts) u100) (get count total-attempts)) u0)
    })
  )
)

(define-private (count-daily-attempts (rank uint) (data {challenge-id: uint, count: uint}))
  (let ((entry (map-get? daily-leaderboard rank)))
    (if (is-some entry)
      {challenge-id: (get challenge-id data), count: (+ (get count data) u1)}
      data
    )
  )
)

(define-public (create-tournament (name (string-ascii 50)) (max-participants uint) (entry-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> max-participants u1) (err u1))
    (asserts! (<= max-participants u32) (err u1))
    (let ((new-tournament-id (+ (var-get tournament-counter) u1)))
      (map-set tournaments
        { tournament-id: new-tournament-id }
        {
          name: name,
          max-participants: max-participants,
          current-participants: u0,
          entry-fee: entry-fee,
          prize-pool: u0,
          status: "REGISTRATION",
          current-round: u0,
          winner: none,
          created-by: tx-sender,
          start-time: u0,
          end-time: u0
        }
      )
      (var-set tournament-counter new-tournament-id)
      (ok new-tournament-id)
    )
  )
)

(define-public (register-for-tournament (tournament-id uint))
  (let (
    (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR_TOURNAMENT_NOT_FOUND))
    (player tx-sender)
    (existing-registration (map-get? tournament-participants { tournament-id: tournament-id, player: player }))
  )
    (asserts! (is-eq (get status tournament) "REGISTRATION") ERR_TOURNAMENT_NOT_OPEN)
    (asserts! (< (get current-participants tournament) (get max-participants tournament)) ERR_TOURNAMENT_FULL)
    (asserts! (is-none existing-registration) ERR_GAME_ALREADY_EXISTS)
    (let ((new-participant-count (+ (get current-participants tournament) u1)))
      (map-set tournaments
        { tournament-id: tournament-id }
        (merge tournament {
          current-participants: new-participant-count,
          prize-pool: (+ (get prize-pool tournament) (get entry-fee tournament))
        })
      )
      (map-set tournament-participants
        { tournament-id: tournament-id, player: player }
        {
          seed: new-participant-count,
          current-round: u0,
          is-eliminated: false,
          total-score: u0,
          matches-won: u0
        }
      )
      (ok true)
    )
  )
)

(define-public (start-tournament (tournament-id uint))
  (let (
    (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR_TOURNAMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status tournament) "REGISTRATION") ERR_TOURNAMENT_IN_PROGRESS)
    (asserts! (>= (get current-participants tournament) u2) (err u1))
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tournament {
        status: "IN_PROGRESS",
        current-round: u1,
        start-time: stacks-block-height
      })
    )
    (unwrap! (create-tournament-round tournament-id u1) (err u1))
    (ok true)
  )
)

(define-public (play-tournament-match (tournament-id uint) (round uint) (match-id uint) (guess (string-ascii 5)))
  (let (
    (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR_TOURNAMENT_NOT_FOUND))
    (match (unwrap! (map-get? tournament-matches { tournament-id: tournament-id, round: round, match-id: match-id }) ERR_MATCH_NOT_FOUND))
    (player tx-sender)
    (is-player1 (is-eq player (get player1 match)))
    (is-player2 (is-eq player (get player2 match)))
    (existing-game (map-get? player-tournament-games { tournament-id: tournament-id, round: round, match-id: match-id, player: player }))
  )
    (asserts! (is-eq (get status tournament) "IN_PROGRESS") ERR_TOURNAMENT_NOT_OPEN)
    (asserts! (is-eq (get current-round tournament) round) (err u1))
    (asserts! (or is-player1 is-player2) ERR_NOT_YOUR_TURN)
    (asserts! (is-eq (get status match) "IN_PROGRESS") ERR_GAME_FINISHED)
    (asserts! (is-valid-word guess) ERR_INVALID_WORD_LENGTH)
    (if (is-none existing-game)
      (start-tournament-game tournament-id round match-id player guess)
      (continue-tournament-game tournament-id round match-id player guess)
    )
  )
)

(define-private (start-tournament-game (tournament-id uint) (round uint) (match-id uint) (player principal) (guess (string-ascii 5)))
  (let (
    (match (unwrap! (map-get? tournament-matches { tournament-id: tournament-id, round: round, match-id: match-id }) ERR_MATCH_NOT_FOUND))
    (target-word (get word match))
    (result (evaluate-guess guess target-word))
    (is-correct (is-winning-result result))
    (score (if is-correct (- u7 u1) u0))
  )
    (map-set player-tournament-games
      { tournament-id: tournament-id, round: round, match-id: match-id, player: player }
      {
        guesses: (list guess),
        results: (list result),
        attempts: u1,
        is-complete: is-correct,
        score: score,
        completed-at: (if is-correct stacks-block-height u0)
      }
    )
    (if is-correct
      (unwrap! (finalize-tournament-match tournament-id round match-id) (err u1))
      true
    )
    (ok {
      guess: guess,
      result: result,
      is-correct: is-correct,
      score: score
    })
  )
)

(define-private (continue-tournament-game (tournament-id uint) (round uint) (match-id uint) (player principal) (guess (string-ascii 5)))
  (let (
    (match (unwrap! (map-get? tournament-matches { tournament-id: tournament-id, round: round, match-id: match-id }) ERR_MATCH_NOT_FOUND))
    (current-game (unwrap! (map-get? player-tournament-games { tournament-id: tournament-id, round: round, match-id: match-id, player: player }) ERR_GAME_NOT_FOUND))
    (target-word (get word match))
    (current-guesses (get guesses current-game))
    (current-results (get results current-game))
    (current-attempts (get attempts current-game))
  )
    (asserts! (not (get is-complete current-game)) ERR_GAME_FINISHED)
    (asserts! (< current-attempts MAX_ATTEMPTS) ERR_MAX_ATTEMPTS_REACHED)
    (let (
      (result (evaluate-guess guess target-word))
      (is-correct (is-winning-result result))
      (new-attempts (+ current-attempts u1))
      (is-game-finished (or is-correct (>= new-attempts MAX_ATTEMPTS)))
      (score (if is-correct (- u7 new-attempts) u0))
    )
      (map-set player-tournament-games
        { tournament-id: tournament-id, round: round, match-id: match-id, player: player }
        (merge current-game {
          guesses: (unwrap-panic (as-max-len? (append current-guesses guess) u6)),
          results: (unwrap-panic (as-max-len? (append current-results result) u6)),
          attempts: new-attempts,
          is-complete: is-game-finished,
          score: score,
          completed-at: (if is-game-finished stacks-block-height u0)
        })
      )
      (if is-game-finished
        (unwrap! (finalize-tournament-match tournament-id round match-id) (err u1))
        true
      )
      (ok {
        guess: guess,
        result: result,
        is-correct: is-correct,
        attempts: new-attempts,
        is-finished: is-game-finished,
        score: score
      })
    )
  )
)

(define-private (create-tournament-round (tournament-id uint) (round uint))
  (let (
    (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR_TOURNAMENT_NOT_FOUND))
    (participants (get current-participants tournament))
  )
    (fold create-match 
      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16)
      {tournament-id: tournament-id, round: round, matches-created: u0, participants: participants}
    )
    (ok true)
  )
)

(define-private (create-match (match-num uint) (data {tournament-id: uint, round: uint, matches-created: uint, participants: uint}))
  (let (
    (needed-matches (/ (get participants data) u2))
    (player1-seed (+ (* (- match-num u1) u2) u1))
    (player2-seed (+ (* (- match-num u1) u2) u2))
  )
    (if (and (<= (get matches-created data) needed-matches) (<= player2-seed (get participants data)))
      (begin
        (match (get-tournament-player-by-seed (get tournament-id data) player1-seed)
          player1 (match (get-tournament-player-by-seed (get tournament-id data) player2-seed)
            player2 (begin
              (map-set tournament-matches
                { tournament-id: (get tournament-id data), round: (get round data), match-id: match-num }
                {
                  player1: player1,
                  player2: player2,
                  word: "WORDS",
                  player1-score: u0,
                  player2-score: u0,
                  player1-attempts: u0,
                  player2-attempts: u0,
                  winner: none,
                  status: "IN_PROGRESS",
                  created-at: stacks-block-height
                }
              )
              {tournament-id: (get tournament-id data), round: (get round data), matches-created: (+ (get matches-created data) u1), participants: (get participants data)}
            )
            data
          )
          data
        )
      )
      data
    )
  )
)

(define-private (get-tournament-player-by-seed (tournament-id uint) (seed uint))
  (some tx-sender)
)

(define-private (find-player-by-seed (player principal) (data {tournament-id: uint, target-seed: uint, found-player: (optional principal)}))
  (if (is-some (get found-player data))
    data
    (match (map-get? tournament-participants { tournament-id: (get tournament-id data), player: player })
      participant (if (is-eq (get seed participant) (get target-seed data))
        {tournament-id: (get tournament-id data), target-seed: (get target-seed data), found-player: (some player)}
        data)
      data
    )
  )
)

(define-private (finalize-tournament-match (tournament-id uint) (round uint) (match-id uint))
  (let (
    (match (unwrap! (map-get? tournament-matches { tournament-id: tournament-id, round: round, match-id: match-id }) ERR_MATCH_NOT_FOUND))
    (player1-game (map-get? player-tournament-games { tournament-id: tournament-id, round: round, match-id: match-id, player: (get player1 match) }))
    (player2-game (map-get? player-tournament-games { tournament-id: tournament-id, round: round, match-id: match-id, player: (get player2 match) }))
  )
    (if (and (is-some player1-game) (is-some player2-game))
      (let (
        (p1-game (unwrap-panic player1-game))
        (p2-game (unwrap-panic player2-game))
        (p1-complete (get is-complete p1-game))
        (p2-complete (get is-complete p2-game))
      )
        (if (and p1-complete p2-complete)
          (let (
            (p1-score (get score p1-game))
            (p2-score (get score p2-game))
            (p1-attempts (get attempts p1-game))
            (p2-attempts (get attempts p2-game))
            (winner (if (> p1-score p2-score) 
              (some (get player1 match))
              (if (> p2-score p1-score)
                (some (get player2 match))
                (if (< p1-attempts p2-attempts)
                  (some (get player1 match))
                  (some (get player2 match))
                )
              )
            ))
          )
            (map-set tournament-matches
              { tournament-id: tournament-id, round: round, match-id: match-id }
              (merge match {
                player1-score: p1-score,
                player2-score: p2-score,
                player1-attempts: p1-attempts,
                player2-attempts: p2-attempts,
                winner: winner,
                status: "COMPLETED"
              })
            )
            (ok true)
          )
          (ok false)
        )
      )
      (ok false)
    )
  )
)

(define-read-only (get-tournament (tournament-id uint))
  (map-get? tournaments { tournament-id: tournament-id })
)

(define-read-only (get-tournament-participants (tournament-id uint))
  (ok (list))
)

(define-private (collect-tournament-participants (player principal) (data {tournament-id: uint, participants: (list 10 principal)}))
  (match (map-get? tournament-participants { tournament-id: (get tournament-id data), player: player })
    participant {tournament-id: (get tournament-id data), participants: (unwrap-panic (as-max-len? (append (get participants data) player) u10))}
    data
  )
)

(define-read-only (get-tournament-match (tournament-id uint) (round uint) (match-id uint))
  (map-get? tournament-matches { tournament-id: tournament-id, round: round, match-id: match-id })
)

(define-read-only (get-player-tournament-game (tournament-id uint) (round uint) (match-id uint) (player principal))
  (map-get? player-tournament-games { tournament-id: tournament-id, round: round, match-id: match-id, player: player })
)

(define-read-only (get-active-tournaments)
  (ok (fold collect-active-tournaments 
    (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)
    {active: (list), counter: (var-get tournament-counter)}
  ))
)

(define-private (collect-active-tournaments (tournament-id uint) (data {active: (list 10 uint), counter: uint}))
  (if (<= tournament-id (get counter data))
    (match (map-get? tournaments { tournament-id: tournament-id })
      tournament (if (or (is-eq (get status tournament) "REGISTRATION") (is-eq (get status tournament) "IN_PROGRESS"))
        {active: (unwrap-panic (as-max-len? (append (get active data) tournament-id) u10)), counter: (get counter data)}
        data)
      data
    )
    data
  )
)

(define-public (earn-powerup (powerup-type (string-ascii 20)) (amount uint))
  (let (
    (player tx-sender)
    (current-powerups (default-to 
      {reveal-letter: u0, eliminate-letters: u0, extra-attempt: u0, double-score: u0, total-earned: u0, total-used: u0}
      (map-get? player-powerups player)))
  )
    (if (is-eq powerup-type "reveal-letter")
      (map-set player-powerups player
        (merge current-powerups {
          reveal-letter: (+ (get reveal-letter current-powerups) amount),
          total-earned: (+ (get total-earned current-powerups) amount)
        }))
      (if (is-eq powerup-type "eliminate-letters")
        (map-set player-powerups player
          (merge current-powerups {
            eliminate-letters: (+ (get eliminate-letters current-powerups) amount),
            total-earned: (+ (get total-earned current-powerups) amount)
          }))
        (if (is-eq powerup-type "extra-attempt")
          (map-set player-powerups player
            (merge current-powerups {
              extra-attempt: (+ (get extra-attempt current-powerups) amount),
              total-earned: (+ (get total-earned current-powerups) amount)
            }))
          (if (is-eq powerup-type "double-score")
            (map-set player-powerups player
              (merge current-powerups {
                double-score: (+ (get double-score current-powerups) amount),
                total-earned: (+ (get total-earned current-powerups) amount)
              }))
            false
          )
        )
      )
    )
    (ok true)
  )
)

(define-public (use-reveal-letter-powerup (game-id uint) (position uint))
  (let (
    (player tx-sender)
    (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
    (powerups (unwrap! (map-get? player-powerups player) ERR_INSUFFICIENT_POWERUPS))
    (game-powerups (default-to 
      {reveal-used: false, eliminate-used: false, extra-used: false, double-used: false, revealed-positions: (list)}
      (map-get? game-powerups-used { game-id: game-id })))
  )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (asserts! (> (get reveal-letter powerups) u0) ERR_INSUFFICIENT_POWERUPS)
    (asserts! (< position WORD_LENGTH) ERR_INVALID_WORD_LENGTH)
    (let (
      (target-word (get target-word game))
      (revealed-char (unwrap-panic (element-at target-word position)))
    )
      (map-set player-powerups player
        (merge powerups {
          reveal-letter: (- (get reveal-letter powerups) u1),
          total-used: (+ (get total-used powerups) u1)
        }))
      (map-set game-powerups-used
        { game-id: game-id }
        (merge game-powerups {
          revealed-positions: (unwrap-panic (as-max-len? (append (get revealed-positions game-powerups) position) u5))
        }))
      (ok {
        position: position,
        letter: revealed-char
      })
    )
  )
)

(define-public (use-eliminate-letters-powerup (game-id uint))
  (let (
    (player tx-sender)
    (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
    (powerups (unwrap! (map-get? player-powerups player) ERR_INSUFFICIENT_POWERUPS))
    (game-powerups (default-to 
      {reveal-used: false, eliminate-used: false, extra-used: false, double-used: false, revealed-positions: (list)}
      (map-get? game-powerups-used { game-id: game-id })))
  )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (asserts! (> (get eliminate-letters powerups) u0) ERR_INSUFFICIENT_POWERUPS)
    (asserts! (not (get eliminate-used game-powerups)) ERR_POWERUP_ALREADY_USED)
    (map-set player-powerups player
      (merge powerups {
        eliminate-letters: (- (get eliminate-letters powerups) u1),
        total-used: (+ (get total-used powerups) u1)
      }))
    (map-set game-powerups-used
      { game-id: game-id }
      (merge game-powerups {
        eliminate-used: true
      }))
    (ok {
      hint: "Three wrong letters eliminated",
      letters-eliminated: u3
    })
  )
)

(define-public (use-extra-attempt-powerup (game-id uint))
  (let (
    (player tx-sender)
    (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
    (powerups (unwrap! (map-get? player-powerups player) ERR_INSUFFICIENT_POWERUPS))
    (game-powerups (default-to 
      {reveal-used: false, eliminate-used: false, extra-used: false, double-used: false, revealed-positions: (list)}
      (map-get? game-powerups-used { game-id: game-id })))
  )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (asserts! (> (get extra-attempt powerups) u0) ERR_INSUFFICIENT_POWERUPS)
    (asserts! (not (get extra-used game-powerups)) ERR_POWERUP_ALREADY_USED)
    (asserts! (is-eq (get attempts game) MAX_ATTEMPTS) ERR_MAX_ATTEMPTS_REACHED)
    (map-set player-powerups player
      (merge powerups {
        extra-attempt: (- (get extra-attempt powerups) u1),
        total-used: (+ (get total-used powerups) u1)
      }))
    (map-set game-powerups-used
      { game-id: game-id }
      (merge game-powerups {
        extra-used: true
      }))
    (ok {
      bonus-attempts: u1,
      message: "One extra attempt granted"
    })
  )
)

(define-public (use-double-score-powerup (game-id uint))
  (let (
    (player tx-sender)
    (game (unwrap! (map-get? games { game-id: game-id }) ERR_GAME_NOT_FOUND))
    (powerups (unwrap! (map-get? player-powerups player) ERR_INSUFFICIENT_POWERUPS))
    (game-powerups (default-to 
      {reveal-used: false, eliminate-used: false, extra-used: false, double-used: false, revealed-positions: (list)}
      (map-get? game-powerups-used { game-id: game-id })))
  )
    (asserts! (is-eq (get player game) player) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-finished game)) ERR_GAME_FINISHED)
    (asserts! (> (get double-score powerups) u0) ERR_INSUFFICIENT_POWERUPS)
    (asserts! (not (get double-used game-powerups)) ERR_POWERUP_ALREADY_USED)
    (map-set player-powerups player
      (merge powerups {
        double-score: (- (get double-score powerups) u1),
        total-used: (+ (get total-used powerups) u1)
      }))
    (map-set game-powerups-used
      { game-id: game-id }
      (merge game-powerups {
        double-used: true
      }))
    (ok {
      multiplier: u2,
      message: "Score will be doubled on win"
    })
  )
)

(define-public (grant-powerups-for-achievement (player principal) (achievement (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (if (is-eq achievement "First Win")
      (unwrap! (earn-powerup "reveal-letter" u2) (err u1))
      (if (is-eq achievement "Veteran Player")
        (unwrap! (earn-powerup "eliminate-letters" u3) (err u1))
        (if (is-eq achievement "Hot Streak")
          (unwrap! (earn-powerup "extra-attempt" u2) (err u1))
          (if (is-eq achievement "Word Master")
            (unwrap! (earn-powerup "double-score" u5) (err u1))
            true
          )
        )
      )
    )
    (ok true)
  )
)

(define-read-only (get-player-powerups (player principal))
  (map-get? player-powerups player)
)

(define-read-only (get-game-powerups-used (game-id uint))
  (map-get? game-powerups-used { game-id: game-id })
)

(define-read-only (get-powerup-prices)
  (ok (var-get powerup-prices))
)

(define-public (update-powerup-prices (reveal uint) (eliminate uint) (extra uint) (double uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set powerup-prices {
      reveal-letter: reveal,
      eliminate-letters: eliminate,
      extra-attempt: extra,
      double-score: double
    })
    (ok true)
  )
)
