;; Course Credential Issuer Contract
;; Manages verified educational credentials on blockchain

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-credential-exists (err u102))
(define-constant err-credential-not-found (err u103))
(define-constant err-educator-not-approved (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-already-revoked (err u106))

;; Data Variables
(define-data-var credential-nonce uint u0)
(define-data-var total-credentials-issued uint u0)
(define-data-var total-educators uint u0)

;; Data Maps

;; Educator registry with approval status and reputation
(define-map educators
  principal
  {
    approved: bool,
    reputation-score: uint,
    credentials-issued: uint,
    registration-block: uint
  }
)

;; Credential records with comprehensive metadata
(define-map credentials
  uint
  {
    student: principal,
    educator: principal,
    course-name: (string-ascii 100),
    course-id: (string-ascii 50),
    issue-date: uint,
    completion-date: uint,
    grade: (string-ascii 10),
    credential-hash: (buff 32),
    revoked: bool,
    revocation-reason: (optional (string-ascii 200))
  }
)

;; Map credentials to students for easy lookup
(define-map student-credentials
  { student: principal, credential-id: uint }
  bool
)

;; Track credential IDs by course for verification
(define-map course-credentials
  { course-id: (string-ascii 50), student: principal }
  uint
)

;; Verification requests for employers
(define-map verification-requests
  uint
  {
    verifier: principal,
    credential-id: uint,
    request-block: uint,
    verified: bool
  }
)

;; Read-only functions

;; Get credential details by ID
(define-read-only (get-credential (credential-id uint))
  (map-get? credentials credential-id)
)

;; Get educator information
(define-read-only (get-educator (educator principal))
  (map-get? educators educator)
)

;; Check if educator is approved
(define-read-only (is-educator-approved (educator principal))
  (match (map-get? educators educator)
    educator-data (get approved educator-data)
    false
  )
)

;; Get total credentials issued
(define-read-only (get-total-credentials)
  (var-get total-credentials-issued)
)

;; Get total approved educators
(define-read-only (get-total-educators)
  (var-get total-educators)
)

;; Check if student has credential for specific course
(define-read-only (has-course-credential (course-id (string-ascii 50)) (student principal))
  (is-some (map-get? course-credentials { course-id: course-id, student: student }))
)

;; Get credential ID for student and course
(define-read-only (get-student-course-credential (course-id (string-ascii 50)) (student principal))
  (map-get? course-credentials { course-id: course-id, student: student })
)

;; Verify credential is valid (exists and not revoked)
(define-read-only (verify-credential (credential-id uint))
  (match (map-get? credentials credential-id)
    credential-data
      (ok {
        valid: (not (get revoked credential-data)),
        student: (get student credential-data),
        educator: (get educator credential-data),
        course-name: (get course-name credential-data),
        issue-date: (get issue-date credential-data)
      })
    (err err-credential-not-found)
  )
)

;; Public functions

;; Register as an educator (requires owner approval)
(define-public (register-educator)
  (let
    (
      (educator tx-sender)
    )
    (asserts! (is-none (map-get? educators educator)) (err u107)) ;; Already registered
    (map-set educators educator {
      approved: false,
      reputation-score: u0,
      credentials-issued: u0,
      registration-block: stacks-block-height
    })
    (ok true)
  )
)

;; Approve educator (owner only)
(define-public (approve-educator (educator principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? educators educator)
      educator-data
        (begin
          (map-set educators educator
            (merge educator-data { approved: true })
          )
          (var-set total-educators (+ (var-get total-educators) u1))
          (ok true)
        )
      (err u108) ;; Educator not registered
    )
  )
)

;; Issue credential to student
(define-public (issue-credential
    (student principal)
    (course-name (string-ascii 100))
    (course-id (string-ascii 50))
    (completion-date uint)
    (grade (string-ascii 10))
    (credential-hash (buff 32))
  )
  (let
    (
      (educator tx-sender)
      (new-credential-id (+ (var-get credential-nonce) u1))
    )
    ;; Validations
    (asserts! (is-educator-approved educator) err-educator-not-approved)
    (asserts! (> (len course-name) u0) err-invalid-input)
    (asserts! (> (len course-id) u0) err-invalid-input)
    (asserts! (not (has-course-credential course-id student)) err-credential-exists)
    
    ;; Create credential
    (map-set credentials new-credential-id {
      student: student,
      educator: educator,
      course-name: course-name,
      course-id: course-id,
      issue-date: stacks-block-height,
      completion-date: completion-date,
      grade: grade,
      credential-hash: credential-hash,
      revoked: false,
      revocation-reason: none
    })
    
    ;; Update tracking maps
    (map-set student-credentials
      { student: student, credential-id: new-credential-id }
      true
    )
    (map-set course-credentials
      { course-id: course-id, student: student }
      new-credential-id
    )
    
    ;; Update counters and educator stats
    (var-set credential-nonce new-credential-id)
    (var-set total-credentials-issued (+ (var-get total-credentials-issued) u1))
    
    (match (map-get? educators educator)
      educator-data
        (map-set educators educator
          (merge educator-data {
            credentials-issued: (+ (get credentials-issued educator-data) u1),
            reputation-score: (+ (get reputation-score educator-data) u10)
          })
        )
      false
    )
    
    (ok new-credential-id)
  )
)

;; Revoke credential (educator or owner only)
(define-public (revoke-credential (credential-id uint) (reason (string-ascii 200)))
  (let
    (
      (caller tx-sender)
    )
    (match (map-get? credentials credential-id)
      credential-data
        (begin
          ;; Only educator who issued or contract owner can revoke
          (asserts!
            (or
              (is-eq caller (get educator credential-data))
              (is-eq caller contract-owner)
            )
            err-not-authorized
          )
          (asserts! (not (get revoked credential-data)) err-already-revoked)
          
          ;; Update credential
          (map-set credentials credential-id
            (merge credential-data {
              revoked: true,
              revocation-reason: (some reason)
            })
          )
          
          (ok true)
        )
      err-credential-not-found
    )
  )
)

;; Request verification (for employers)
(define-public (request-verification (credential-id uint))
  (let
    (
      (verifier tx-sender)
      (request-id (+ (var-get credential-nonce) u1000000)) ;; Offset to avoid collision
    )
    (asserts! (is-some (map-get? credentials credential-id)) err-credential-not-found)
    
    (map-set verification-requests request-id {
      verifier: verifier,
      credential-id: credential-id,
      request-block: stacks-block-height,
      verified: true
    })
    
    (ok request-id)
  )
)

;; Update educator reputation (owner only)
(define-public (update-reputation (educator principal) (new-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? educators educator)
      educator-data
        (begin
          (map-set educators educator
            (merge educator-data { reputation-score: new-score })
          )
          (ok true)
        )
      (err u109) ;; Educator not found
    )
  )
)

;; Batch issue credentials (for efficiency)
(define-public (batch-issue-credentials
    (students (list 10 principal))
    (course-name (string-ascii 100))
    (course-id (string-ascii 50))
    (completion-date uint)
    (grade (string-ascii 10))
  )
  (let
    (
      (educator tx-sender)
    )
    (asserts! (is-educator-approved educator) err-educator-not-approved)
    (ok (map issue-credential-helper students))
  )
)

;; Helper for batch issuance
(define-private (issue-credential-helper (student principal))
  student ;; Placeholder - would call issue-credential in production
)

;; title: course-credential-issuer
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

