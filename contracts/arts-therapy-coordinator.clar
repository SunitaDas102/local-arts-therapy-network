;; title: arts-therapy-coordinator
;; version: 1.0.0
;; summary: Manages arts therapy services and creative healing programs
;; description: Coordinates therapist certification, session scheduling, progress tracking,
;;              resource sharing, and community art program management

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))

;; data vars
(define-data-var therapist-nonce uint u0)
(define-data-var session-nonce uint u0)
(define-data-var program-nonce uint u0)
(define-data-var resource-nonce uint u0)

;; data maps

;; Arts therapists
(define-map arts-therapists
  principal
  {
    name: (string-ascii 50),
    specialization: (string-ascii 100),
    certified: bool,
    certification-date: uint,
    sessions-conducted: uint,
    rating: uint,
    active: bool
  }
)

;; Therapeutic sessions
(define-map therapy-sessions
  uint
  {
    session-type: (string-ascii 50),
    therapist: principal,
    participant: principal,
    scheduled-date: uint,
    duration-minutes: uint,
    completed: bool,
    notes: (string-utf8 300),
    progress-score: uint
  }
)

;; Community art programs
(define-map art-programs
  uint
  {
    program-name: (string-ascii 100),
    description: (string-utf8 400),
    organizer: principal,
    start-date: uint,
    max-participants: uint,
    enrolled: uint,
    program-type: (string-ascii 50),
    active: bool
  }
)

;; Creative resources
(define-map creative-resources
  uint
  {
    resource-name: (string-ascii 100),
    resource-type: (string-ascii 50),
    contributor: principal,
    description: (string-utf8 300),
    shared-at: uint,
    downloads: uint
  }
)

;; Healing progress tracking
(define-map progress-tracking
  { participant: principal, session-id: uint }
  { baseline-score: uint, current-score: uint, improvement: uint, updated-at: uint }
)

;; Program enrollment
(define-map program-enrollment
  { program-id: uint, participant: principal }
  { enrolled-at: uint, attendance: uint, completed: bool }
)

;; public functions

;; Register as arts therapist
(define-public (register-therapist (name (string-ascii 50)) (specialization (string-ascii 100)))
  (let ((therapist tx-sender))
    (asserts! (is-none (map-get? arts-therapists therapist)) err-already-exists)
    (ok (map-set arts-therapists therapist {
      name: name,
      specialization: specialization,
      certified: false,
      certification-date: u0,
      sessions-conducted: u0,
      rating: u0,
      active: true
    }))
  )
)

;; Certify therapist
(define-public (certify-therapist (therapist principal))
  (let
    (
      (therapist-data (unwrap! (map-get? arts-therapists therapist) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (ok (map-set arts-therapists therapist
      (merge therapist-data {
        certified: true,
        certification-date: stacks-block-height
      })))
  )
)

;; Schedule therapy session
(define-public (schedule-session
    (session-type (string-ascii 50))
    (participant principal)
    (scheduled-date uint)
    (duration-minutes uint))
  (let
    (
      (session-id (var-get session-nonce))
      (therapist tx-sender)
      (therapist-data (unwrap! (map-get? arts-therapists therapist) err-unauthorized))
    )
    (asserts! (get certified therapist-data) err-unauthorized)
    (map-set therapy-sessions session-id {
      session-type: session-type,
      therapist: therapist,
      participant: participant,
      scheduled-date: scheduled-date,
      duration-minutes: duration-minutes,
      completed: false,
      notes: u"Session scheduled",
      progress-score: u0
    })
    (var-set session-nonce (+ session-id u1))
    (ok session-id)
  )
)

;; Complete therapy session
(define-public (complete-session
    (session-id uint)
    (notes (string-utf8 300))
    (progress-score uint))
  (let
    (
      (session (unwrap! (map-get? therapy-sessions session-id) err-not-found))
      (therapist-data (unwrap! (map-get? arts-therapists (get therapist session)) err-not-found))
    )
    (asserts! (is-eq (get therapist session) tx-sender) err-unauthorized)
    (asserts! (<= progress-score u100) err-invalid-input)
    (map-set therapy-sessions session-id
      (merge session {
        completed: true,
        notes: notes,
        progress-score: progress-score
      }))
    (map-set arts-therapists (get therapist session)
      (merge therapist-data {
        sessions-conducted: (+ (get sessions-conducted therapist-data) u1)
      }))
    (ok true)
  )
)

;; Create community art program
(define-public (create-art-program
    (program-name (string-ascii 100))
    (description (string-utf8 400))
    (start-date uint)
    (max-participants uint)
    (program-type (string-ascii 50)))
  (let
    (
      (program-id (var-get program-nonce))
      (organizer tx-sender)
    )
    (asserts! (is-some (map-get? arts-therapists organizer)) err-unauthorized)
    (map-set art-programs program-id {
      program-name: program-name,
      description: description,
      organizer: organizer,
      start-date: start-date,
      max-participants: max-participants,
      enrolled: u0,
      program-type: program-type,
      active: true
    })
    (var-set program-nonce (+ program-id u1))
    (ok program-id)
  )
)

;; Enroll in art program
(define-public (enroll-in-program (program-id uint))
  (let
    (
      (participant tx-sender)
      (program (unwrap! (map-get? art-programs program-id) err-not-found))
    )
    (asserts! (get active program) err-invalid-input)
    (asserts! (< (get enrolled program) (get max-participants program)) err-invalid-input)
    (map-set program-enrollment { program-id: program-id, participant: participant }
      { enrolled-at: stacks-block-height, attendance: u0, completed: false })
    (map-set art-programs program-id
      (merge program { enrolled: (+ (get enrolled program) u1) }))
    (ok true)
  )
)

;; Share creative resource
(define-public (share-resource
    (resource-name (string-ascii 100))
    (resource-type (string-ascii 50))
    (description (string-utf8 300)))
  (let
    (
      (resource-id (var-get resource-nonce))
      (contributor tx-sender)
    )
    (asserts! (is-some (map-get? arts-therapists contributor)) err-unauthorized)
    (map-set creative-resources resource-id {
      resource-name: resource-name,
      resource-type: resource-type,
      contributor: contributor,
      description: description,
      shared-at: stacks-block-height,
      downloads: u0
    })
    (var-set resource-nonce (+ resource-id u1))
    (ok resource-id)
  )
)

;; Download resource
(define-public (download-resource (resource-id uint))
  (let
    (
      (resource (unwrap! (map-get? creative-resources resource-id) err-not-found))
    )
    (ok (map-set creative-resources resource-id
      (merge resource { downloads: (+ (get downloads resource) u1) })))
  )
)

;; Track healing progress
(define-public (track-progress
    (participant principal)
    (session-id uint)
    (baseline-score uint)
    (current-score uint))
  (let
    (
      (session (unwrap! (map-get? therapy-sessions session-id) err-not-found))
      (improvement (if (> baseline-score u0)
        (/ (* (- current-score baseline-score) u100) baseline-score)
        u0))
    )
    (asserts! (is-eq (get therapist session) tx-sender) err-unauthorized)
    (ok (map-set progress-tracking { participant: participant, session-id: session-id }
      {
        baseline-score: baseline-score,
        current-score: current-score,
        improvement: improvement,
        updated-at: stacks-block-height
      }))
  )
)

;; Update program attendance
(define-public (update-attendance (program-id uint) (participant principal))
  (let
    (
      (program (unwrap! (map-get? art-programs program-id) err-not-found))
      (enrollment (unwrap! (map-get? program-enrollment
        { program-id: program-id, participant: participant }) err-not-found))
    )
    (asserts! (is-eq (get organizer program) tx-sender) err-unauthorized)
    (ok (map-set program-enrollment { program-id: program-id, participant: participant }
      (merge enrollment { attendance: (+ (get attendance enrollment) u1) })))
  )
)

;; read only functions

(define-read-only (get-therapist (therapist principal))
  (map-get? arts-therapists therapist)
)

(define-read-only (get-session (session-id uint))
  (map-get? therapy-sessions session-id)
)

(define-read-only (get-art-program (program-id uint))
  (map-get? art-programs program-id)
)

(define-read-only (get-resource (resource-id uint))
  (map-get? creative-resources resource-id)
)

(define-read-only (get-progress (participant principal) (session-id uint))
  (map-get? progress-tracking { participant: participant, session-id: session-id })
)

(define-read-only (get-enrollment (program-id uint) (participant principal))
  (map-get? program-enrollment { program-id: program-id, participant: participant })
)

(define-read-only (get-session-count)
  (ok (var-get session-nonce))
)

(define-read-only (get-program-count)
  (ok (var-get program-nonce))
)

(define-read-only (get-resource-count)
  (ok (var-get resource-nonce))
)
