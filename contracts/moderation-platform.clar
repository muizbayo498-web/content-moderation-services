;; Content Moderation Services Platform
;; Smart contract for content review with screening, policy enforcement, and quality assurance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var next-moderator-id uint u1)
(define-data-var next-policy-id uint u1)
(define-data-var next-escalation-id uint u1)

;; Data Maps
(define-map content-items
  { content-id: uint }
  {
    content-hash: (string-ascii 64),
    content-type: (string-ascii 30),
    platform: (string-ascii 50),
    submitter: principal,
    submission-date: uint,
    moderation-status: (string-ascii 20),
    assigned-moderator: uint,
    priority-level: uint
  }
)

(define-map moderators
  { moderator-id: uint }
  {
    principal: principal,
    moderator-name: (string-ascii 100),
    specialization: (string-ascii 50),
    certification-level: uint,
    active: bool,
    total-reviews: uint,
    accuracy-rating: uint
  }
)

(define-map moderation-policies
  { policy-id: uint }
  {
    policy-name: (string-ascii 100),
    policy-category: (string-ascii 50),
    severity-level: uint,
    auto-action: (string-ascii 20),
    active: bool,
    created-date: uint
  }
)

(define-map review-decisions
  { content-id: uint }
  {
    moderator-id: uint,
    decision: (string-ascii 20),
    policy-violated: uint,
    confidence-score: uint,
    review-date: uint,
    review-notes: (string-ascii 500),
    escalated: bool
  }
)

(define-map escalations
  { escalation-id: uint }
  {
    content-id: uint,
    escalated-by: uint,
    escalation-reason: (string-ascii 200),
    escalation-date: uint,
    senior-moderator: uint,
    resolution-status: (string-ascii 20),
    final-decision: (string-ascii 20)
  }
)

(define-map quality-assessments
  { content-id: uint, assessment-date: uint }
  {
    accuracy-score: uint,
    timeliness-score: uint,
    policy-compliance: uint,
    reviewer-feedback: (string-ascii 300),
    training-recommended: bool
  }
)

;; Public Functions

;; Register a new moderator
(define-public (register-moderator (moderator-principal principal) (moderator-name (string-ascii 100)) (specialization (string-ascii 50)) (certification-level uint))
  (let ((moderator-id (var-get next-moderator-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? moderators { moderator-id: moderator-id })) err-already-exists)
    (map-set moderators
      { moderator-id: moderator-id }
      {
        principal: moderator-principal,
        moderator-name: moderator-name,
        specialization: specialization,
        certification-level: certification-level,
        active: true,
        total-reviews: u0,
        accuracy-rating: u0
      }
    )
    (var-set next-moderator-id (+ moderator-id u1))
    (ok moderator-id)
  )
)

;; Submit content for moderation
(define-public (submit-content (content-hash (string-ascii 64)) (content-type (string-ascii 30)) (platform (string-ascii 50)) (priority-level uint))
  (let ((content-id (var-get next-content-id)))
    (map-set content-items
      { content-id: content-id }
      {
        content-hash: content-hash,
        content-type: content-type,
        platform: platform,
        submitter: tx-sender,
        submission-date: stacks-block-height,
        moderation-status: "pending",
        assigned-moderator: u0,
        priority-level: priority-level
      }
    )
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

;; Create moderation policy
(define-public (create-policy (policy-name (string-ascii 100)) (policy-category (string-ascii 50)) (severity-level uint) (auto-action (string-ascii 20)))
  (let ((policy-id (var-get next-policy-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set moderation-policies
      { policy-id: policy-id }
      {
        policy-name: policy-name,
        policy-category: policy-category,
        severity-level: severity-level,
        auto-action: auto-action,
        active: true,
        created-date: stacks-block-height
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

;; Assign content to moderator
(define-public (assign-content (content-id uint) (moderator-id uint))
  (let (
    (content-data (unwrap! (map-get? content-items { content-id: content-id }) err-not-found))
    (moderator-data (unwrap! (map-get? moderators { moderator-id: moderator-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active moderator-data) err-unauthorized)
    (map-set content-items
      { content-id: content-id }
      (merge content-data {
        assigned-moderator: moderator-id,
        moderation-status: "assigned"
      })
    )
    (ok true)
  )
)

;; Submit moderation review
(define-public (submit-review (content-id uint) (decision (string-ascii 20)) (policy-violated uint) (confidence-score uint) (review-notes (string-ascii 500)))
  (let (
    (content-data (unwrap! (map-get? content-items { content-id: content-id }) err-not-found))
    (moderator-data (unwrap! (map-get? moderators { moderator-id: (get assigned-moderator content-data) }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get principal moderator-data)) err-unauthorized)
    (map-set review-decisions
      { content-id: content-id }
      {
        moderator-id: (get assigned-moderator content-data),
        decision: decision,
        policy-violated: policy-violated,
        confidence-score: confidence-score,
        review-date: stacks-block-height,
        review-notes: review-notes,
        escalated: false
      }
    )
    ;; Update content status
    (map-set content-items
      { content-id: content-id }
      (merge content-data { moderation-status: "reviewed" })
    )
    ;; Update moderator stats
    (map-set moderators
      { moderator-id: (get assigned-moderator content-data) }
      (merge moderator-data { total-reviews: (+ (get total-reviews moderator-data) u1) })
    )
    (ok true)
  )
)

;; Escalate content review
(define-public (escalate-content (content-id uint) (escalation-reason (string-ascii 200)) (senior-moderator uint))
  (let (
    (escalation-id (var-get next-escalation-id))
    (content-data (unwrap! (map-get? content-items { content-id: content-id }) err-not-found))
    (review-data (unwrap! (map-get? review-decisions { content-id: content-id }) err-not-found))
    (senior-mod-data (unwrap! (map-get? moderators { moderator-id: senior-moderator }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get principal senior-mod-data))) err-unauthorized)
    (map-set escalations
      { escalation-id: escalation-id }
      {
        content-id: content-id,
        escalated-by: (get moderator-id review-data),
        escalation-reason: escalation-reason,
        escalation-date: stacks-block-height,
        senior-moderator: senior-moderator,
        resolution-status: "pending",
        final-decision: "pending"
      }
    )
    ;; Update review as escalated
    (map-set review-decisions
      { content-id: content-id }
      (merge review-data { escalated: true })
    )
    ;; Update content status
    (map-set content-items
      { content-id: content-id }
      (merge content-data { moderation-status: "escalated" })
    )
    (var-set next-escalation-id (+ escalation-id u1))
    (ok escalation-id)
  )
)

;; Resolve escalation
(define-public (resolve-escalation (escalation-id uint) (final-decision (string-ascii 20)))
  (let (
    (escalation-data (unwrap! (map-get? escalations { escalation-id: escalation-id }) err-not-found))
    (senior-mod-data (unwrap! (map-get? moderators { moderator-id: (get senior-moderator escalation-data) }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get principal senior-mod-data))) err-unauthorized)
    (map-set escalations
      { escalation-id: escalation-id }
      (merge escalation-data {
        resolution-status: "resolved",
        final-decision: final-decision
      })
    )
    ;; Update content status
    (map-set content-items
      { content-id: (get content-id escalation-data) }
      (merge (unwrap! (map-get? content-items { content-id: (get content-id escalation-data) }) err-not-found) {
        moderation-status: "resolved"
      })
    )
    (ok true)
  )
)

;; Record quality assessment
(define-public (record-quality-assessment (content-id uint) (accuracy-score uint) (timeliness-score uint) (policy-compliance uint) (reviewer-feedback (string-ascii 300)) (training-recommended bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? content-items { content-id: content-id })) err-not-found)
    (map-set quality-assessments
      { content-id: content-id, assessment-date: stacks-block-height }
      {
        accuracy-score: accuracy-score,
        timeliness-score: timeliness-score,
        policy-compliance: policy-compliance,
        reviewer-feedback: reviewer-feedback,
        training-recommended: training-recommended
      }
    )
    (ok true)
  )
)

;; Update moderator accuracy rating
(define-public (update-moderator-rating (moderator-id uint) (accuracy-rating uint))
  (let (
    (moderator-data (unwrap! (map-get? moderators { moderator-id: moderator-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set moderators
      { moderator-id: moderator-id }
      (merge moderator-data { accuracy-rating: accuracy-rating })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get content information
(define-read-only (get-content (content-id uint))
  (map-get? content-items { content-id: content-id })
)

;; Get moderator information
(define-read-only (get-moderator (moderator-id uint))
  (map-get? moderators { moderator-id: moderator-id })
)

;; Get policy information
(define-read-only (get-policy (policy-id uint))
  (map-get? moderation-policies { policy-id: policy-id })
)

;; Get review decision
(define-read-only (get-review (content-id uint))
  (map-get? review-decisions { content-id: content-id })
)

;; Get escalation information
(define-read-only (get-escalation (escalation-id uint))
  (map-get? escalations { escalation-id: escalation-id })
)

;; Get quality assessment
(define-read-only (get-quality-assessment (content-id uint) (assessment-date uint))
  (map-get? quality-assessments { content-id: content-id, assessment-date: assessment-date })
)

;; Get next content ID
(define-read-only (get-next-content-id)
  (var-get next-content-id)
)

;; Get next moderator ID
(define-read-only (get-next-moderator-id)
  (var-get next-moderator-id)
)

;; Get next policy ID
(define-read-only (get-next-policy-id)
  (var-get next-policy-id)
)

;; Get next escalation ID
(define-read-only (get-next-escalation-id)
  (var-get next-escalation-id)
)


;; title: moderation-platform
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

