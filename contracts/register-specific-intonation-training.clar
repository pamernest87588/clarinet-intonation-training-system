;; title: register-specific-intonation-training
;; version: 1.0.0
;; summary: Register-specific intonation training for clarinet players
;; description: Provides exercises targeting problematic notes like throat tones and altissimo register,
;; displays visual feedback showing pitch drift in real-time with cent deviation, offers voicing exercises
;; teaching embouchure adjustments for each register, compares student intonation against professional
;; standards across entire range, and creates custom warm-up routines focusing on individual intonation weaknesses.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-register (err u102))
(define-constant err-invalid-pitch (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-unauthorized (err u105))

;; Register types
(define-constant register-chalumeau u1)
(define-constant register-throat u2)
(define-constant register-clarion u3)
(define-constant register-altissimo u4)

;; Pitch deviation thresholds in cents
(define-constant excellent-threshold u5)
(define-constant good-threshold u10)
(define-constant acceptable-threshold u20)

;; Data Variables
(define-data-var total-students uint u0)
(define-data-var total-exercises uint u0)
(define-data-var total-sessions uint u0)

;; Data Maps
(define-map students
  principal
  {
    student-id: uint,
    total-practice-time: uint,
    exercises-completed: uint,
    average-deviation: uint,
    weakest-register: uint,
    registered-at: uint
  }
)

(define-map exercise-results
  { student: principal, session-id: uint }
  {
    register-type: uint,
    note-frequency: uint,
    pitch-deviation: uint,
    timestamp: uint,
    duration: uint,
    performance-rating: uint
  }
)

(define-map register-statistics
  { student: principal, register: uint }
  {
    attempts: uint,
    total-deviation: uint,
    best-deviation: uint,
    worst-deviation: uint,
    last-practiced: uint
  }
)

(define-map custom-warmups
  principal
  {
    warmup-id: uint,
    target-register: uint,
    focus-notes: (list 10 uint),
    recommended-duration: uint,
    created-at: uint
  }
)

(define-map professional-standards
  { register: uint, note: uint }
  {
    ideal-deviation: uint,
    acceptable-range: uint,
    common-tendency: (string-ascii 20)
  }
)

;; Public Functions

;; Register a new student
(define-public (register-student)
  (let
    (
      (student-id (+ (var-get total-students) u1))
    )
    (asserts! (is-none (map-get? students tx-sender)) err-already-exists)
    (map-set students tx-sender {
      student-id: student-id,
      total-practice-time: u0,
      exercises-completed: u0,
      average-deviation: u0,
      weakest-register: u0,
      registered-at: stacks-block-height
    })
    (var-set total-students student-id)
    (ok student-id)
  )
)

;; Record an exercise result
(define-public (record-exercise (register-type uint) (note-frequency uint) (pitch-deviation uint) (duration uint))
  (let
    (
      (student-data (unwrap! (map-get? students tx-sender) err-not-found))
      (session-id (+ (var-get total-sessions) u1))
      (rating (calculate-performance-rating pitch-deviation))
    )
    (asserts! (is-valid-register register-type) err-invalid-register)
    (asserts! (> note-frequency u0) err-invalid-pitch)
    
    ;; Record exercise result
    (map-set exercise-results
      { student: tx-sender, session-id: session-id }
      {
        register-type: register-type,
        note-frequency: note-frequency,
        pitch-deviation: pitch-deviation,
        timestamp: stacks-block-height,
        duration: duration,
        performance-rating: rating
      }
    )
    
    ;; Update student statistics
    (map-set students tx-sender (merge student-data {
      exercises-completed: (+ (get exercises-completed student-data) u1),
      total-practice-time: (+ (get total-practice-time student-data) duration)
    }))
    
    ;; Update register statistics
    (update-register-stats tx-sender register-type pitch-deviation)
    
    (var-set total-sessions session-id)
    (ok session-id)
  )
)

;; Create a custom warm-up routine
(define-public (create-custom-warmup (target-register uint) (focus-notes (list 10 uint)) (duration uint))
  (let
    (
      (warmup-id (+ (var-get total-exercises) u1))
    )
    (asserts! (is-some (map-get? students tx-sender)) err-not-found)
    (asserts! (is-valid-register target-register) err-invalid-register)
    
    (map-set custom-warmups tx-sender {
      warmup-id: warmup-id,
      target-register: target-register,
      focus-notes: focus-notes,
      recommended-duration: duration,
      created-at: stacks-block-height
    })
    
    (var-set total-exercises warmup-id)
    (ok warmup-id)
  )
)

;; Set professional standard for a note in a register
(define-public (set-professional-standard (register uint) (note uint) (ideal-dev uint) (acceptable-range uint) (tendency (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-valid-register register) err-invalid-register)
    
    (map-set professional-standards
      { register: register, note: note }
      {
        ideal-deviation: ideal-dev,
        acceptable-range: acceptable-range,
        common-tendency: tendency
      }
    )
    (ok true)
  )
)

;; Read-Only Functions

;; Get student profile
(define-read-only (get-student-profile (student principal))
  (map-get? students student)
)

;; Get exercise result
(define-read-only (get-exercise-result (student principal) (session-id uint))
  (map-get? exercise-results { student: student, session-id: session-id })
)

;; Get register statistics for a student
(define-read-only (get-register-stats (student principal) (register uint))
  (map-get? register-statistics { student: student, register: register })
)

;; Get custom warmup
(define-read-only (get-custom-warmup (student principal))
  (map-get? custom-warmups student)
)

;; Get professional standard
(define-read-only (get-professional-standard (register uint) (note uint))
  (map-get? professional-standards { register: register, note: note })
)

;; Get total statistics
(define-read-only (get-total-stats)
  {
    total-students: (var-get total-students),
    total-exercises: (var-get total-exercises),
    total-sessions: (var-get total-sessions)
  }
)

;; Calculate average deviation for a student in a specific register
(define-read-only (calculate-register-average (student principal) (register uint))
  (let
    (
      (stats (map-get? register-statistics { student: student, register: register }))
    )
    (match stats
      stat-data
        (if (> (get attempts stat-data) u0)
          (ok (/ (get total-deviation stat-data) (get attempts stat-data)))
          (ok u0)
        )
      (ok u0)
    )
  )
)

;; Private Functions

;; Validate register type
(define-private (is-valid-register (register uint))
  (or
    (is-eq register register-chalumeau)
    (or
      (is-eq register register-throat)
      (or
        (is-eq register register-clarion)
        (is-eq register register-altissimo)
      )
    )
  )
)

;; Calculate performance rating based on pitch deviation
(define-private (calculate-performance-rating (deviation uint))
  (if (<= deviation excellent-threshold)
    u5
    (if (<= deviation good-threshold)
      u4
      (if (<= deviation acceptable-threshold)
        u3
        (if (<= deviation (* acceptable-threshold u2))
          u2
          u1
        )
      )
    )
  )
)

;; Update register statistics
(define-private (update-register-stats (student principal) (register uint) (deviation uint))
  (let
    (
      (current-stats (default-to
        { attempts: u0, total-deviation: u0, best-deviation: u999, worst-deviation: u0, last-practiced: u0 }
        (map-get? register-statistics { student: student, register: register })
      ))
    )
    (map-set register-statistics
      { student: student, register: register }
      {
        attempts: (+ (get attempts current-stats) u1),
        total-deviation: (+ (get total-deviation current-stats) deviation),
        best-deviation: (if (< deviation (get best-deviation current-stats)) deviation (get best-deviation current-stats)),
        worst-deviation: (if (> deviation (get worst-deviation current-stats)) deviation (get worst-deviation current-stats)),
        last-practiced: stacks-block-height
      }
    )
    true
  )
)
