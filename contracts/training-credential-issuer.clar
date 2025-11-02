;; title: training-credential-issuer
;; version: 1.0.0
;; summary: Issues and manages workforce training credentials
;; description: Handles certificate issuance, verification, skill tracking, and learner records

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-not-found (err u501))
(define-constant err-unauthorized (err u502))
(define-constant err-already-issued (err u503))
(define-constant err-not-completed (err u504))
(define-constant err-invalid-score (err u505))

;; Data Variables
(define-data-var total-programs uint u0)
(define-data-var total-credentials uint u0)
(define-data-var total-learners uint u0)
(define-data-var total-issuers uint u0)

;; Data Maps

;; Training providers/issuers
(define-map training-issuers
  principal
  {
    issuer-name: (string-ascii 100),
    registered-at: uint,
    is-verified: bool,
    total-issued: uint,
    accreditation-level: uint
  }
)

;; Training programs
(define-map training-programs
  uint
  {
    program-name: (string-ascii 100),
    issuer: principal,
    skill-category: (string-ascii 50),
    duration-blocks: uint,
    passing-score: uint,
    is-active: bool,
    total-completions: uint
  }
)

;; Learner profiles
(define-map learners
  principal
  {
    learner-name: (string-ascii 100),
    registered-at: uint,
    total-credentials: uint,
    total-skills: uint
  }
)

;; Training enrollments
(define-map enrollments
  { program-id: uint, learner: principal }
  {
    enrolled-at: uint,
    start-block: uint,
    completion-block: (optional uint),
    final-score: uint,
    status: (string-ascii 15)
  }
)

;; Issued credentials
(define-map credentials
  uint
  {
    program-id: uint,
    learner: principal,
    issuer: principal,
    issued-at: uint,
    credential-hash: (buff 32),
    completion-score: uint,
    expiry-block: (optional uint),
    is-revoked: bool
  }
)

(define-map learner-credentials principal (list 50 uint))

;; Skills acquired
(define-map learner-skills
  { learner: principal, skill-id: uint }
  {
    skill-name: (string-ascii 50),
    skill-level: uint,
    acquired-at: uint,
    verified-by: principal
  }
)

(define-map learner-skill-count principal uint)

;; Employer verifications
(define-map employer-verifications
  { credential-id: uint, employer: principal }
  {
    verified-at: uint,
    verification-notes: (string-ascii 150)
  }
)

;; Public Functions

;; Register training issuer
(define-public (register-issuer 
    (issuer-name (string-ascii 100))
    (accreditation-level uint))
  (begin
    (asserts! (<= accreditation-level u5) err-invalid-score)
    (map-set training-issuers tx-sender {
      issuer-name: issuer-name,
      registered-at: block-height,
      is-verified: false,
      total-issued: u0,
      accreditation-level: accreditation-level
    })
    (var-set total-issuers (+ (var-get total-issuers) u1))
    (ok true)
  )
)

;; Verify issuer (admin only)
(define-public (verify-issuer (issuer principal))
  (let ((issuer-data (unwrap! (map-get? training-issuers issuer) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set training-issuers issuer
      (merge issuer-data { is-verified: true }))
    (ok true)
  )
)

;; Create training program
(define-public (create-program
    (program-name (string-ascii 100))
    (skill-category (string-ascii 50))
    (duration-blocks uint)
    (passing-score uint))
  (let
    (
      (issuer-data (unwrap! (map-get? training-issuers tx-sender) err-not-found))
      (program-id (var-get total-programs))
    )
    (asserts! (get is-verified issuer-data) err-unauthorized)
    (asserts! (<= passing-score u100) err-invalid-score)
    (map-set training-programs program-id {
      program-name: program-name,
      issuer: tx-sender,
      skill-category: skill-category,
      duration-blocks: duration-blocks,
      passing-score: passing-score,
      is-active: true,
      total-completions: u0
    })
    (var-set total-programs (+ program-id u1))
    (ok program-id)
  )
)

;; Register learner
(define-public (register-learner (learner-name (string-ascii 100)))
  (begin
    (map-set learners tx-sender {
      learner-name: learner-name,
      registered-at: block-height,
      total-credentials: u0,
      total-skills: u0
    })
    (var-set total-learners (+ (var-get total-learners) u1))
    (ok true)
  )
)

;; Enroll in program
(define-public (enroll-in-program (program-id uint))
  (let
    (
      (program-data (unwrap! (map-get? training-programs program-id) err-not-found))
      (learner-data (unwrap! (map-get? learners tx-sender) err-not-found))
    )
    (asserts! (get is-active program-data) err-unauthorized)
    (map-set enrollments
      { program-id: program-id, learner: tx-sender }
      {
        enrolled-at: block-height,
        start-block: block-height,
        completion-block: none,
        final-score: u0,
        status: "enrolled"
      })
    (ok true)
  )
)

;; Record completion
(define-public (record-completion
    (program-id uint)
    (learner principal)
    (final-score uint))
  (let
    (
      (program-data (unwrap! (map-get? training-programs program-id) err-not-found))
      (enrollment (unwrap! (map-get? enrollments { program-id: program-id, learner: learner }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get issuer program-data)) err-unauthorized)
    (asserts! (<= final-score u100) err-invalid-score)
    (map-set enrollments
      { program-id: program-id, learner: learner }
      (merge enrollment {
        completion-block: (some block-height),
        final-score: final-score,
        status: (if (>= final-score (get passing-score program-data)) "completed" "failed")
      }))
    (if (>= final-score (get passing-score program-data))
      (map-set training-programs program-id
        (merge program-data {
          total-completions: (+ (get total-completions program-data) u1)
        }))
      true)
    (ok true)
  )
)

;; Issue credential
(define-public (issue-credential
    (program-id uint)
    (learner principal)
    (credential-hash (buff 32))
    (expiry-duration (optional uint)))
  (let
    (
      (program-data (unwrap! (map-get? training-programs program-id) err-not-found))
      (enrollment (unwrap! (map-get? enrollments { program-id: program-id, learner: learner }) err-not-found))
      (learner-data (unwrap! (map-get? learners learner) err-not-found))
      (issuer-data (unwrap! (map-get? training-issuers tx-sender) err-not-found))
      (credential-id (var-get total-credentials))
      (expiry (match expiry-duration
        duration (some (+ block-height duration))
        none))
    )
    (asserts! (is-eq tx-sender (get issuer program-data)) err-unauthorized)
    (asserts! (is-eq (get status enrollment) "completed") err-not-completed)
    (map-set credentials credential-id {
      program-id: program-id,
      learner: learner,
      issuer: tx-sender,
      issued-at: block-height,
      credential-hash: credential-hash,
      completion-score: (get final-score enrollment),
      expiry-block: expiry,
      is-revoked: false
    })
    ;; Update learner credentials list
    (match (map-get? learner-credentials learner)
      existing-list
        (map-set learner-credentials learner 
          (unwrap-panic (as-max-len? (append existing-list credential-id) u50)))
      (map-set learner-credentials learner (list credential-id)))
    ;; Update counters
    (map-set learners learner
      (merge learner-data {
        total-credentials: (+ (get total-credentials learner-data) u1)
      }))
    (map-set training-issuers tx-sender
      (merge issuer-data {
        total-issued: (+ (get total-issued issuer-data) u1)
      }))
    (var-set total-credentials (+ credential-id u1))
    (ok credential-id)
  )
)

;; Add skill to learner profile
(define-public (add-skill
    (learner principal)
    (skill-name (string-ascii 50))
    (skill-level uint))
  (let
    (
      (issuer-data (unwrap! (map-get? training-issuers tx-sender) err-not-found))
      (learner-data (unwrap! (map-get? learners learner) err-not-found))
      (skill-id (default-to u0 (map-get? learner-skill-count learner)))
    )
    (asserts! (get is-verified issuer-data) err-unauthorized)
    (asserts! (<= skill-level u5) err-invalid-score)
    (map-set learner-skills
      { learner: learner, skill-id: skill-id }
      {
        skill-name: skill-name,
        skill-level: skill-level,
        acquired-at: block-height,
        verified-by: tx-sender
      })
    (map-set learner-skill-count learner (+ skill-id u1))
    (map-set learners learner
      (merge learner-data {
        total-skills: (+ (get total-skills learner-data) u1)
      }))
    (ok skill-id)
  )
)

;; Employer verifies credential
(define-public (verify-credential
    (credential-id uint)
    (verification-notes (string-ascii 150)))
  (let
    ((credential-data (unwrap! (map-get? credentials credential-id) err-not-found)))
    (asserts! (not (get is-revoked credential-data)) err-unauthorized)
    (map-set employer-verifications
      { credential-id: credential-id, employer: tx-sender }
      {
        verified-at: block-height,
        verification-notes: verification-notes
      })
    (ok true)
  )
)

;; Revoke credential
(define-public (revoke-credential (credential-id uint))
  (let
    ((credential-data (unwrap! (map-get? credentials credential-id) err-not-found)))
    (asserts! (is-eq tx-sender (get issuer credential-data)) err-unauthorized)
    (map-set credentials credential-id
      (merge credential-data { is-revoked: true }))
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-issuer-info (issuer principal))
  (ok (map-get? training-issuers issuer)))

(define-read-only (get-program-info (program-id uint))
  (ok (map-get? training-programs program-id)))

(define-read-only (get-learner-info (learner principal))
  (ok (map-get? learners learner)))

(define-read-only (get-enrollment (program-id uint) (learner principal))
  (ok (map-get? enrollments { program-id: program-id, learner: learner })))

(define-read-only (get-credential (credential-id uint))
  (ok (map-get? credentials credential-id)))

(define-read-only (get-learner-credentials (learner principal))
  (ok (map-get? learner-credentials learner)))

(define-read-only (get-learner-skill (learner principal) (skill-id uint))
  (ok (map-get? learner-skills { learner: learner, skill-id: skill-id })))

(define-read-only (get-employer-verification (credential-id uint) (employer principal))
  (ok (map-get? employer-verifications { credential-id: credential-id, employer: employer })))

(define-read-only (get-total-programs)
  (ok (var-get total-programs)))

(define-read-only (get-total-credentials)
  (ok (var-get total-credentials)))

(define-read-only (get-total-learners)
  (ok (var-get total-learners)))

(define-read-only (get-total-issuers)
  (ok (var-get total-issuers)))

(define-read-only (is-credential-valid (credential-id uint))
  (match (map-get? credentials credential-id)
    cred
      (ok (and
        (not (get is-revoked cred))
        (match (get expiry-block cred)
          expiry (< block-height expiry)
          true)))
    (ok false)))
