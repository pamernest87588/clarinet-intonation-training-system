;; title: ensemble-tuning-and-blend
;; version: 1.0.0
;; summary: Ensemble tuning and blend training for clarinet players
;; description: Simulates ensemble scenarios requiring matching pitch with other instruments,
;; trains just intonation and equal temperament awareness for different musical contexts,
;; provides chord tuning exercises practicing major, minor, and seventh chords, develops
;; listening skills identifying when clarinet is sharp or flat within ensemble, and creates
;; duet exercises requiring precise intonation matching with recorded partner.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-chord (err u202))
(define-constant err-invalid-temperament (err u203))
(define-constant err-already-exists (err u204))
(define-constant err-unauthorized (err u205))
(define-constant err-invalid-partner (err u206))

;; Chord types
(define-constant chord-major u1)
(define-constant chord-minor u2)
(define-constant chord-dominant-seventh u3)
(define-constant chord-major-seventh u4)
(define-constant chord-minor-seventh u5)

;; Temperament types
(define-constant temperament-equal u1)
(define-constant temperament-just u2)
(define-constant temperament-pythagorean u3)

;; Instrument types for ensemble
(define-constant instrument-clarinet u1)
(define-constant instrument-flute u2)
(define-constant instrument-oboe u3)
(define-constant instrument-bassoon u4)
(define-constant instrument-violin u5)
(define-constant instrument-cello u6)

;; Tuning accuracy thresholds
(define-constant perfect-blend u3)
(define-constant excellent-blend u7)
(define-constant good-blend u12)
(define-constant acceptable-blend u20)

;; Data Variables
(define-data-var total-players uint u0)
(define-data-var total-ensemble-sessions uint u0)
(define-data-var total-duets uint u0)

;; Data Maps
(define-map players
  principal
  {
    player-id: uint,
    ensemble-sessions-completed: uint,
    duets-completed: uint,
    average-blend-score: uint,
    preferred-temperament: uint,
    registered-at: uint
  }
)

(define-map ensemble-sessions
  { player: principal, session-id: uint }
  {
    chord-type: uint,
    temperament-type: uint,
    partner-instrument: uint,
    pitch-deviation: uint,
    blend-quality: uint,
    timestamp: uint,
    duration: uint
  }
)

(define-map chord-practice-stats
  { player: principal, chord-type: uint }
  {
    attempts: uint,
    successful-attempts: uint,
    total-deviation: uint,
    best-performance: uint,
    last-practiced: uint
  }
)

(define-map temperament-proficiency
  { player: principal, temperament: uint }
  {
    sessions: uint,
    accuracy-score: uint,
    confidence-level: uint,
    last-trained: uint
  }
)

(define-map duet-exercises
  { player: principal, duet-id: uint }
  {
    partner-player: (optional principal),
    partner-instrument: uint,
    target-pitch: uint,
    achieved-deviation: uint,
    synchronization-score: uint,
    completed-at: uint
  }
)

(define-map listening-assessments
  principal
  {
    sharp-identifications: uint,
    flat-identifications: uint,
    correct-identifications: uint,
    assessment-accuracy: uint,
    last-assessment: uint
  }
)

;; Public Functions

;; Register a new player
(define-public (register-player)
  (let
    (
      (player-id (+ (var-get total-players) u1))
    )
    (asserts! (is-none (map-get? players tx-sender)) err-already-exists)
    (map-set players tx-sender {
      player-id: player-id,
      ensemble-sessions-completed: u0,
      duets-completed: u0,
      average-blend-score: u0,
      preferred-temperament: temperament-equal,
      registered-at: stacks-block-height
    })
    (var-set total-players player-id)
    (ok player-id)
  )
)

;; Record an ensemble practice session
(define-public (record-ensemble-session (chord-type uint) (temperament-type uint) (partner-instrument uint) (pitch-deviation uint) (duration uint))
  (let
    (
      (player-data (unwrap! (map-get? players tx-sender) err-not-found))
      (session-id (+ (var-get total-ensemble-sessions) u1))
      (blend-quality (calculate-blend-quality pitch-deviation))
    )
    (asserts! (is-valid-chord chord-type) err-invalid-chord)
    (asserts! (is-valid-temperament temperament-type) err-invalid-temperament)
    
    ;; Record session
    (map-set ensemble-sessions
      { player: tx-sender, session-id: session-id }
      {
        chord-type: chord-type,
        temperament-type: temperament-type,
        partner-instrument: partner-instrument,
        pitch-deviation: pitch-deviation,
        blend-quality: blend-quality,
        timestamp: stacks-block-height,
        duration: duration
      }
    )
    
    ;; Update player statistics
    (map-set players tx-sender (merge player-data {
      ensemble-sessions-completed: (+ (get ensemble-sessions-completed player-data) u1)
    }))
    
    ;; Update chord practice stats
    (update-chord-stats tx-sender chord-type pitch-deviation blend-quality)
    
    ;; Update temperament proficiency
    (update-temperament-proficiency tx-sender temperament-type blend-quality)
    
    (var-set total-ensemble-sessions session-id)
    (ok session-id)
  )
)

;; Record a duet exercise
(define-public (record-duet-exercise (partner-player (optional principal)) (partner-instrument uint) (target-pitch uint) (achieved-deviation uint) (sync-score uint))
  (let
    (
      (player-data (unwrap! (map-get? players tx-sender) err-not-found))
      (duet-id (+ (var-get total-duets) u1))
    )
    (asserts! (is-some (map-get? players tx-sender)) err-not-found)
    
    (map-set duet-exercises
      { player: tx-sender, duet-id: duet-id }
      {
        partner-player: partner-player,
        partner-instrument: partner-instrument,
        target-pitch: target-pitch,
        achieved-deviation: achieved-deviation,
        synchronization-score: sync-score,
        completed-at: stacks-block-height
      }
    )
    
    ;; Update player duet count
    (map-set players tx-sender (merge player-data {
      duets-completed: (+ (get duets-completed player-data) u1)
    }))
    
    (var-set total-duets duet-id)
    (ok duet-id)
  )
)

;; Record listening assessment results
(define-public (record-listening-assessment (sharp-count uint) (flat-count uint) (correct-count uint))
  (let
    (
      (total-attempts (+ sharp-count flat-count))
      (accuracy (if (> total-attempts u0)
                  (/ (* correct-count u100) total-attempts)
                  u0))
    )
    (asserts! (is-some (map-get? players tx-sender)) err-not-found)
    
    (map-set listening-assessments tx-sender {
      sharp-identifications: sharp-count,
      flat-identifications: flat-count,
      correct-identifications: correct-count,
      assessment-accuracy: accuracy,
      last-assessment: stacks-block-height
    })
    (ok accuracy)
  )
)

;; Update player's preferred temperament
(define-public (set-preferred-temperament (temperament uint))
  (let
    (
      (player-data (unwrap! (map-get? players tx-sender) err-not-found))
    )
    (asserts! (is-valid-temperament temperament) err-invalid-temperament)
    
    (map-set players tx-sender (merge player-data {
      preferred-temperament: temperament
    }))
    (ok true)
  )
)

;; Read-Only Functions

;; Get player profile
(define-read-only (get-player-profile (player principal))
  (map-get? players player)
)

;; Get ensemble session details
(define-read-only (get-ensemble-session (player principal) (session-id uint))
  (map-get? ensemble-sessions { player: player, session-id: session-id })
)

;; Get chord practice statistics
(define-read-only (get-chord-stats (player principal) (chord-type uint))
  (map-get? chord-practice-stats { player: player, chord-type: chord-type })
)

;; Get temperament proficiency
(define-read-only (get-temperament-proficiency (player principal) (temperament uint))
  (map-get? temperament-proficiency { player: player, temperament: temperament })
)

;; Get duet exercise details
(define-read-only (get-duet-exercise (player principal) (duet-id uint))
  (map-get? duet-exercises { player: player, duet-id: duet-id })
)

;; Get listening assessment results
(define-read-only (get-listening-assessment (player principal))
  (map-get? listening-assessments player)
)

;; Get total statistics
(define-read-only (get-total-stats)
  {
    total-players: (var-get total-players),
    total-ensemble-sessions: (var-get total-ensemble-sessions),
    total-duets: (var-get total-duets)
  }
)

;; Calculate overall blend score for a player
(define-read-only (calculate-overall-blend-score (player principal))
  (let
    (
      (player-data (map-get? players player))
    )
    (match player-data
      data
        (ok (get average-blend-score data))
      (ok u0)
    )
  )
)

;; Private Functions

;; Validate chord type
(define-private (is-valid-chord (chord uint))
  (or
    (is-eq chord chord-major)
    (or
      (is-eq chord chord-minor)
      (or
        (is-eq chord chord-dominant-seventh)
        (or
          (is-eq chord chord-major-seventh)
          (is-eq chord chord-minor-seventh)
        )
      )
    )
  )
)

;; Validate temperament type
(define-private (is-valid-temperament (temperament uint))
  (or
    (is-eq temperament temperament-equal)
    (or
      (is-eq temperament temperament-just)
      (is-eq temperament temperament-pythagorean)
    )
  )
)

;; Calculate blend quality based on pitch deviation
(define-private (calculate-blend-quality (deviation uint))
  (if (<= deviation perfect-blend)
    u5
    (if (<= deviation excellent-blend)
      u4
      (if (<= deviation good-blend)
        u3
        (if (<= deviation acceptable-blend)
          u2
          u1
        )
      )
    )
  )
)

;; Update chord practice statistics
(define-private (update-chord-stats (player principal) (chord-type uint) (deviation uint) (blend-quality uint))
  (let
    (
      (current-stats (default-to
        { attempts: u0, successful-attempts: u0, total-deviation: u0, best-performance: u0, last-practiced: u0 }
        (map-get? chord-practice-stats { player: player, chord-type: chord-type })
      ))
      (is-successful (>= blend-quality u3))
    )
    (map-set chord-practice-stats
      { player: player, chord-type: chord-type }
      {
        attempts: (+ (get attempts current-stats) u1),
        successful-attempts: (if is-successful
                               (+ (get successful-attempts current-stats) u1)
                               (get successful-attempts current-stats)),
        total-deviation: (+ (get total-deviation current-stats) deviation),
        best-performance: (if (> blend-quality (get best-performance current-stats))
                            blend-quality
                            (get best-performance current-stats)),
        last-practiced: stacks-block-height
      }
    )
    true
  )
)

;; Update temperament proficiency
(define-private (update-temperament-proficiency (player principal) (temperament uint) (accuracy uint))
  (let
    (
      (current-prof (default-to
        { sessions: u0, accuracy-score: u0, confidence-level: u0, last-trained: u0 }
        (map-get? temperament-proficiency { player: player, temperament: temperament })
      ))
      (new-sessions (+ (get sessions current-prof) u1))
      (new-accuracy (/ (+ (get accuracy-score current-prof) accuracy) u2))
    )
    (map-set temperament-proficiency
      { player: player, temperament: temperament }
      {
        sessions: new-sessions,
        accuracy-score: new-accuracy,
        confidence-level: (if (>= new-sessions u10) u5 (if (>= new-sessions u5) u3 u1)),
        last-trained: stacks-block-height
      }
    )
    true
  )
)
