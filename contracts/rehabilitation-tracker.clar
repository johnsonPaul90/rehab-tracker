;; Physical Rehabilitation Tracking Smart Contract
;; Tracks exercise compliance, pain levels, progress, and provider communication

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))

;; Data Variables
(define-data-var next-patient-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-provider-id uint u1)
(define-data-var next-message-id uint u1)
(define-data-var next-milestone-id uint u1)

;; Patient data structure
(define-map patients
  { patient-id: uint }
  {
    patient-address: principal,
    injury-type: (string-ascii 50),
    start-date: uint,
    provider-id: uint,
    active: bool
  }
)

;; Exercise session tracking
(define-map exercise-sessions
  { session-id: uint }
  {
    patient-id: uint,
    exercise-type: (string-ascii 50),
    duration-minutes: uint,
    completion-rate: uint, ;; 0-100 percentage
    pain-level-before: uint, ;; 1-10 scale
    pain-level-after: uint, ;; 1-10 scale
    session-date: uint,
    notes: (optional (string-ascii 200))
  }
)

;; Healthcare provider data
(define-map providers
  { provider-id: uint }
  {
    provider-address: principal,
    name: (string-ascii 50),
    specialty: (string-ascii 30),
    verified: bool
  }
)

;; Provider-patient assignments
(define-map provider-assignments
  { provider-id: uint, patient-id: uint }
  { assigned-date: uint, active: bool }
)

;; Progress milestones
(define-map progress-milestones
  { patient-id: uint, milestone-id: uint }
  {
    description: (string-ascii 100),
    target-date: uint,
    achieved: bool,
    achievement-date: (optional uint)
  }
)

;; Communication messages between providers and patients
(define-map messages
  { message-id: uint }
  {
    from-address: principal,
    to-address: principal,
    patient-id: uint,
    message-type: (string-ascii 20), ;; "instruction", "update", "concern"
    content: (string-ascii 300),
    timestamp: uint,
    read: bool
  }
)

;; Helper functions
(define-private (is-valid-pain-level (level uint))
  (and (>= level u1) (<= level u10))
)

(define-private (is-valid-completion-rate (rate uint))
  (<= rate u100)
)

;; Public functions

;; Register a new healthcare provider
(define-public (register-provider (name (string-ascii 50)) (specialty (string-ascii 30)))
  (let ((provider-id (var-get next-provider-id)))
    (map-set providers
      { provider-id: provider-id }
      {
        provider-address: tx-sender,
        name: name,
        specialty: specialty,
        verified: false
      }
    )
    (var-set next-provider-id (+ provider-id u1))
    (ok provider-id)
  )
)

;; Verify a healthcare provider (owner only)
(define-public (verify-provider (provider-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? providers { provider-id: provider-id })
      provider-data
      (begin
        (map-set providers
          { provider-id: provider-id }
          (merge provider-data { verified: true })
        )
        (ok true)
      )
      err-not-found
    )
  )
)

;; Register a new patient
(define-public (register-patient (injury-type (string-ascii 50)) (provider-id uint))
  (let ((patient-id (var-get next-patient-id)))
    (asserts! (is-some (map-get? providers { provider-id: provider-id })) err-not-found)
    (map-set patients
      { patient-id: patient-id }
      {
        patient-address: tx-sender,
        injury-type: injury-type,
        start-date: stacks-block-height,
        provider-id: provider-id,
        active: true
      }
    )
    (map-set provider-assignments
      { provider-id: provider-id, patient-id: patient-id }
      { assigned-date: stacks-block-height, active: true }
    )
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Log an exercise session
(define-public (log-exercise-session 
  (patient-id uint)
  (exercise-type (string-ascii 50))
  (duration-minutes uint)
  (completion-rate uint)
  (pain-level-before uint)
  (pain-level-after uint)
  (notes (optional (string-ascii 200)))
)
  (let ((session-id (var-get next-session-id)))
    (asserts! (is-valid-pain-level pain-level-before) err-invalid-data)
    (asserts! (is-valid-pain-level pain-level-after) err-invalid-data)
    (asserts! (is-valid-completion-rate completion-rate) err-invalid-data)
    (match (map-get? patients { patient-id: patient-id })
      patient-data
      (begin
        (asserts! (is-eq tx-sender (get patient-address patient-data)) err-unauthorized)
        (map-set exercise-sessions
          { session-id: session-id }
          {
            patient-id: patient-id,
            exercise-type: exercise-type,
            duration-minutes: duration-minutes,
            completion-rate: completion-rate,
            pain-level-before: pain-level-before,
            pain-level-after: pain-level-after,
            session-date: stacks-block-height,
            notes: notes
          }
        )
        (var-set next-session-id (+ session-id u1))
        (ok session-id)
      )
      err-not-found
    )
  )
)

;; Set progress milestone by provider
(define-public (set-milestone
  (patient-id uint)
  (description (string-ascii 100))
  (target-date uint)
)
  (let ((milestone-id (var-get next-milestone-id)))
    (match (map-get? patients { patient-id: patient-id })
      patient-data
      (match (map-get? providers { provider-id: (get provider-id patient-data) })
        provider-data
        (begin
          (asserts! (is-eq tx-sender (get provider-address provider-data)) err-unauthorized)
          (map-set progress-milestones
            { patient-id: patient-id, milestone-id: milestone-id }
            {
              description: description,
              target-date: target-date,
              achieved: false,
              achievement-date: none
            }
          )
          (var-set next-milestone-id (+ milestone-id u1))
          (ok milestone-id)
        )
        err-not-found
      )
      err-not-found
    )
  )
)

;; Mark milestone as achieved by patient
(define-public (achieve-milestone (patient-id uint) (milestone-id uint))
  (match (map-get? patients { patient-id: patient-id })
    patient-data
    (begin
      (asserts! (is-eq tx-sender (get patient-address patient-data)) err-unauthorized)
      (match (map-get? progress-milestones { patient-id: patient-id, milestone-id: milestone-id })
        milestone-data
        (begin
          (map-set progress-milestones
            { patient-id: patient-id, milestone-id: milestone-id }
            (merge milestone-data { achieved: true, achievement-date: (some stacks-block-height) })
          )
          (ok true)
        )
        err-not-found
      )
    )
    err-not-found
  )
)

;; Send message between provider and patient
(define-public (send-message
  (to-address principal)
  (patient-id uint)
  (message-type (string-ascii 20))
  (content (string-ascii 300))
)
  (let ((message-id (var-get next-message-id)))
    (map-set messages
      { message-id: message-id }
      {
        from-address: tx-sender,
        to-address: to-address,
        patient-id: patient-id,
        message-type: message-type,
        content: content,
        timestamp: stacks-block-height,
        read: false
      }
    )
    (var-set next-message-id (+ message-id u1))
    (ok message-id)
  )
)

;; Mark message as read
(define-public (mark-message-read (message-id uint))
  (match (map-get? messages { message-id: message-id })
    message-data
    (begin
      (asserts! (is-eq tx-sender (get to-address message-data)) err-unauthorized)
      (map-set messages
        { message-id: message-id }
        (merge message-data { read: true })
      )
      (ok true)
    )
    err-not-found
  )
)

;; Read-only functions

;; Get patient information
(define-read-only (get-patient (patient-id uint))
  (map-get? patients { patient-id: patient-id })
)

;; Get provider information
(define-read-only (get-provider (provider-id uint))
  (map-get? providers { provider-id: provider-id })
)

;; Get exercise session
(define-read-only (get-exercise-session (session-id uint))
  (map-get? exercise-sessions { session-id: session-id })
)

;; Get progress milestone
(define-read-only (get-milestone (patient-id uint) (milestone-id uint))
  (map-get? progress-milestones { patient-id: patient-id, milestone-id: milestone-id })
)

;; Get message
(define-read-only (get-message (message-id uint))
  (map-get? messages { message-id: message-id })
)

;; Get provider assignment
(define-read-only (get-provider-assignment (provider-id uint) (patient-id uint))
  (map-get? provider-assignments { provider-id: provider-id, patient-id: patient-id })
)


;; title: rehabilitation-tracker
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

