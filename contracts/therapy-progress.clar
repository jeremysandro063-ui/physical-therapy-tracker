;; Physical Therapy Progress Tracking Smart Contract
;; Manages patient rehabilitation monitoring with exercise compliance,
;; recovery milestones, and provider communication

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PATIENT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SESSION (err u102))
(define-constant ERR_INVALID_MILESTONE (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))

;; Data Variables
(define-data-var next-patient-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-milestone-id uint u1)

;; Data Maps
;; Patient registry
(define-map patients
  { patient-id: uint }
  {
    patient-address: principal,
    provider-address: principal,
    condition: (string-ascii 100),
    start-date: uint,
    target-sessions: uint,
    completed-sessions: uint,
    active: bool
  }
)

;; Exercise sessions tracking
(define-map therapy-sessions
  { session-id: uint }
  {
    patient-id: uint,
    exercise-type: (string-ascii 50),
    duration-minutes: uint,
    intensity-level: uint,
    compliance-score: uint,
    notes: (string-ascii 200),
    session-date: uint,
    verified-by-provider: bool
  }
)

;; Recovery milestones
(define-map recovery-milestones
  { milestone-id: uint }
  {
    patient-id: uint,
    milestone-type: (string-ascii 100),
    target-date: uint,
    achieved-date: (optional uint),
    progress-percentage: uint,
    provider-notes: (string-ascii 200),
    achieved: bool
  }
)

;; Provider communications
(define-map provider-messages
  { patient-id: uint, message-id: uint }
  {
    from-provider: principal,
    message: (string-ascii 300),
    timestamp: uint,
    message-type: (string-ascii 30)
  }
)

(define-map patient-message-count
  { patient-id: uint }
  { count: uint }
)

;; Patient address to ID mapping
(define-map patient-lookup
  { patient-address: principal }
  { patient-id: uint }
)

;; Private Functions
(define-private (get-patient-id-by-address (patient-addr principal))
  (get patient-id (map-get? patient-lookup { patient-address: patient-addr }))
)

;; Public Functions

;; Register new patient
(define-public (register-patient (patient-addr principal) (condition (string-ascii 100)) (target-sessions uint))
  (let (
    (patient-id (var-get next-patient-id))
  )
    (asserts! (is-none (map-get? patient-lookup { patient-address: patient-addr })) ERR_ALREADY_EXISTS)
    (map-set patients
      { patient-id: patient-id }
      {
        patient-address: patient-addr,
        provider-address: tx-sender,
        condition: condition,
        start-date: stacks-block-height,
        target-sessions: target-sessions,
        completed-sessions: u0,
        active: true
      }
    )
    (map-set patient-lookup
      { patient-address: patient-addr }
      { patient-id: patient-id }
    )
    (map-set patient-message-count
      { patient-id: patient-id }
      { count: u0 }
    )
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Record therapy session
(define-public (record-session (exercise-type (string-ascii 50)) (duration uint) (intensity uint) (compliance uint) (notes (string-ascii 200)))
  (let (
    (patient-id-opt (get-patient-id-by-address tx-sender))
    (session-id (var-get next-session-id))
  )
    (asserts! (is-some patient-id-opt) ERR_PATIENT_NOT_FOUND)
    (let ((patient-id (unwrap-panic patient-id-opt)))
      (asserts! (<= compliance u100) (err u105))
      (asserts! (<= intensity u10) (err u106))
      (map-set therapy-sessions
        { session-id: session-id }
        {
          patient-id: patient-id,
          exercise-type: exercise-type,
          duration-minutes: duration,
          intensity-level: intensity,
          compliance-score: compliance,
          notes: notes,
          session-date: stacks-block-height,
          verified-by-provider: false
        }
      )
      ;; Update completed sessions count
      (match (map-get? patients { patient-id: patient-id })
        patient-data (map-set patients
          { patient-id: patient-id }
          (merge patient-data { completed-sessions: (+ (get completed-sessions patient-data) u1) })
        )
        false
      )
      (var-set next-session-id (+ session-id u1))
      (ok session-id)
    )
  )
)

;; Provider verifies session
(define-public (verify-session (session-id uint))
  (let ((session-opt (map-get? therapy-sessions { session-id: session-id })))
    (asserts! (is-some session-opt) ERR_INVALID_SESSION)
    (let (
      (session-data (unwrap-panic session-opt))
      (patient-data-opt (map-get? patients { patient-id: (get patient-id session-data) }))
    )
      (asserts! (is-some patient-data-opt) ERR_PATIENT_NOT_FOUND)
      (let ((patient-data (unwrap-panic patient-data-opt)))
        (asserts! (is-eq tx-sender (get provider-address patient-data)) ERR_UNAUTHORIZED)
        (map-set therapy-sessions
          { session-id: session-id }
          (merge session-data { verified-by-provider: true })
        )
        (ok true)
      )
    )
  )
)

;; Create recovery milestone
(define-public (create-milestone (patient-addr principal) (milestone-type (string-ascii 100)) (target-date uint) (notes (string-ascii 200)))
  (let (
    (patient-id-opt (get-patient-id-by-address patient-addr))
    (milestone-id (var-get next-milestone-id))
  )
    (asserts! (is-some patient-id-opt) ERR_PATIENT_NOT_FOUND)
    (let (
      (patient-id (unwrap-panic patient-id-opt))
      (patient-data-opt (map-get? patients { patient-id: patient-id }))
    )
      (asserts! (is-some patient-data-opt) ERR_PATIENT_NOT_FOUND)
      (let ((patient-data (unwrap-panic patient-data-opt)))
        (asserts! (is-eq tx-sender (get provider-address patient-data)) ERR_UNAUTHORIZED)
        (map-set recovery-milestones
          { milestone-id: milestone-id }
          {
            patient-id: patient-id,
            milestone-type: milestone-type,
            target-date: target-date,
            achieved-date: none,
            progress-percentage: u0,
            provider-notes: notes,
            achieved: false
          }
        )
        (var-set next-milestone-id (+ milestone-id u1))
        (ok milestone-id)
      )
    )
  )
)

;; Update milestone progress
(define-public (update-milestone-progress (milestone-id uint) (progress uint))
  (let ((milestone-opt (map-get? recovery-milestones { milestone-id: milestone-id })))
    (asserts! (is-some milestone-opt) ERR_INVALID_MILESTONE)
    (let (
      (milestone-data (unwrap-panic milestone-opt))
      (patient-data-opt (map-get? patients { patient-id: (get patient-id milestone-data) }))
    )
      (asserts! (is-some patient-data-opt) ERR_PATIENT_NOT_FOUND)
      (let ((patient-data (unwrap-panic patient-data-opt)))
        (asserts! (or (is-eq tx-sender (get provider-address patient-data)) 
                      (is-eq tx-sender (get patient-address patient-data))) ERR_UNAUTHORIZED)
        (asserts! (<= progress u100) (err u107))
        (map-set recovery-milestones
          { milestone-id: milestone-id }
          (merge milestone-data { 
            progress-percentage: progress,
            achieved: (is-eq progress u100),
            achieved-date: (if (is-eq progress u100) (some stacks-block-height) none)
          })
        )
        (ok true)
      )
    )
  )
)

;; Send provider message
(define-public (send-provider-message (patient-addr principal) (message (string-ascii 300)) (msg-type (string-ascii 30)))
  (let ((patient-id-opt (get-patient-id-by-address patient-addr)))
    (asserts! (is-some patient-id-opt) ERR_PATIENT_NOT_FOUND)
    (let (
      (patient-id (unwrap-panic patient-id-opt))
      (patient-data-opt (map-get? patients { patient-id: patient-id }))
      (msg-count-data (default-to { count: u0 } (map-get? patient-message-count { patient-id: patient-id })))
    )
      (asserts! (is-some patient-data-opt) ERR_PATIENT_NOT_FOUND)
      (let ((patient-data (unwrap-panic patient-data-opt)))
        (asserts! (is-eq tx-sender (get provider-address patient-data)) ERR_UNAUTHORIZED)
        (let ((message-id (+ (get count msg-count-data) u1)))
          (map-set provider-messages
            { patient-id: patient-id, message-id: message-id }
            {
              from-provider: tx-sender,
              message: message,
            timestamp: stacks-block-height,
              message-type: msg-type
            }
          )
          (map-set patient-message-count
            { patient-id: patient-id }
            { count: message-id }
          )
          (ok message-id)
        )
      )
    )
  )
)

;; Read-only functions

;; Get patient information
(define-read-only (get-patient-info (patient-addr principal))
  (let ((patient-id-opt (get-patient-id-by-address patient-addr)))
    (match patient-id-opt
      patient-id (map-get? patients { patient-id: patient-id })
      none
    )
  )
)

;; Get therapy session
(define-read-only (get-session (session-id uint))
  (map-get? therapy-sessions { session-id: session-id })
)

;; Get recovery milestone
(define-read-only (get-milestone (milestone-id uint))
  (map-get? recovery-milestones { milestone-id: milestone-id })
)

;; Get provider message
(define-read-only (get-provider-message (patient-addr principal) (message-id uint))
  (let ((patient-id-opt (get-patient-id-by-address patient-addr)))
    (match patient-id-opt
      patient-id (map-get? provider-messages { patient-id: patient-id, message-id: message-id })
      none
    )
  )
)

;; Get patient's progress summary
(define-read-only (get-progress-summary (patient-addr principal))
  (let ((patient-id-opt (get-patient-id-by-address patient-addr)))
    (match patient-id-opt
      patient-id (
        match (map-get? patients { patient-id: patient-id })
          patient-data (
            some {
              patient-id: patient-id,
              completed-sessions: (get completed-sessions patient-data),
              target-sessions: (get target-sessions patient-data),
              progress-percentage: (if (> (get target-sessions patient-data) u0)
                                    (/ (* (get completed-sessions patient-data) u100) (get target-sessions patient-data))
                                    u0),
              condition: (get condition patient-data),
              start-date: (get start-date patient-data),
              active: (get active patient-data)
            }
          )
          none
      )
      none
    )
  )
)
