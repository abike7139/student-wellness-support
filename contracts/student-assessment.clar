;; title: Student Assessment Contract
;; version: 1.0.0
;; summary: Comprehensive student wellness assessment and monitoring system
;; description: Manages holistic student assessments, wellness profiles, and progress tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STUDENT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-SCORE (err u102))
(define-constant ERR-ASSESSMENT-EXISTS (err u103))
(define-constant ERR-INVALID-CATEGORY (err u104))
(define-constant ERR-ALREADY-REGISTERED (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Assessment categories
(define-constant ACADEMIC u1)
(define-constant EMOTIONAL u2)
(define-constant SOCIAL u3)
(define-constant PHYSICAL u4)
(define-constant BEHAVIORAL u5)

;; Wellness status levels
(define-constant STATUS-EXCELLENT u1)
(define-constant STATUS-GOOD u2)
(define-constant STATUS-NEEDS-ATTENTION u3)
(define-constant STATUS-CRITICAL u4)

;; Data structures
(define-map students
  principal
  {
    student-id: (string-ascii 50),
    enrolled-date: uint,
    grade-level: uint,
    active: bool,
    guardian: (optional principal),
    emergency-contact: (string-ascii 100)
  }
)

(define-map assessments
  { student: principal, assessment-id: uint }
  {
    date: uint,
    assessor: principal,
    academic-score: uint,
    emotional-score: uint,
    social-score: uint,
    physical-score: uint,
    behavioral-score: uint,
    overall-score: uint,
    notes: (string-ascii 500),
    recommendations: (string-ascii 500),
    next-assessment-due: uint
  }
)

(define-map wellness-profiles
  principal
  {
    current-overall-score: uint,
    status: uint,
    risk-level: uint,
    intervention-needed: bool,
    last-updated: uint,
    assessor: principal,
    goals: (string-ascii 300),
    strengths: (string-ascii 300),
    areas-for-improvement: (string-ascii 300)
  }
)

(define-map assessment-history
  principal
  {
    total-assessments: uint,
    first-assessment: uint,
    latest-assessment: uint,
    average-score: uint,
    trend-direction: (string-ascii 20)
  }
)

;; Data variables
(define-data-var next-assessment-id uint u1)
(define-data-var total-students uint u0)
(define-data-var assessment-frequency uint u2629800) ;; 30 days in seconds

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-authorized-assessor (student principal))
  (or (is-contract-owner)
      (is-eq tx-sender student)
      (match (map-get? students student)
        student-data (match (get guardian student-data)
          guardian (is-eq tx-sender guardian)
          false
        )
        false
      )
  )
)

;; Validation functions
(define-private (is-valid-score (score uint))
  (and (>= score u0) (<= score u100))
)

(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u5))
)

(define-private (is-valid-status (status uint))
  (and (>= status u1) (<= status u4))
)

(define-private (calculate-overall-score (academic uint) (emotional uint) (social uint) (physical uint) (behavioral uint))
  (/ (+ academic emotional social physical behavioral) u5)
)

(define-private (determine-wellness-status (overall-score uint))
  (if (>= overall-score u85)
    STATUS-EXCELLENT
    (if (>= overall-score u70)
      STATUS-GOOD
      (if (>= overall-score u50)
        STATUS-NEEDS-ATTENTION
        STATUS-CRITICAL
      )
    )
  )
)

(define-private (calculate-risk-level (overall-score uint))
  (if (>= overall-score u70)
    u1  ;; Low risk
    (if (>= overall-score u50)
      u2  ;; Medium risk
      u3  ;; High risk
    )
  )
)

;; Public functions
(define-public (register-student (student-id (string-ascii 50)) (grade-level uint) (guardian (optional principal)) (emergency-contact (string-ascii 100)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? students tx-sender)) ERR-ALREADY-REGISTERED)
    (map-set students tx-sender
      {
        student-id: student-id,
        enrolled-date: block-height,
        grade-level: grade-level,
        active: true,
        guardian: guardian,
        emergency-contact: emergency-contact
      }
    )
    (var-set total-students (+ (var-get total-students) u1))
    (ok tx-sender)
  )
)

(define-public (conduct-assessment 
  (student principal)
  (academic-score uint)
  (emotional-score uint)
  (social-score uint)
  (physical-score uint)
  (behavioral-score uint)
  (notes (string-ascii 500))
  (recommendations (string-ascii 500))
)
  (let (
    (assessment-id (var-get next-assessment-id))
    (overall-score (calculate-overall-score academic-score emotional-score social-score physical-score behavioral-score))
    (wellness-status (determine-wellness-status overall-score))
    (risk-level (calculate-risk-level overall-score))
    (intervention-needed (< overall-score u50))
  )
    (asserts! (is-authorized-assessor student) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? students student)) ERR-STUDENT-NOT-FOUND)
    (asserts! (is-valid-score academic-score) ERR-INVALID-SCORE)
    (asserts! (is-valid-score emotional-score) ERR-INVALID-SCORE)
    (asserts! (is-valid-score social-score) ERR-INVALID-SCORE)
    (asserts! (is-valid-score physical-score) ERR-INVALID-SCORE)
    (asserts! (is-valid-score behavioral-score) ERR-INVALID-SCORE)

    ;; Create assessment record
    (map-set assessments { student: student, assessment-id: assessment-id }
      {
        date: block-height,
        assessor: tx-sender,
        academic-score: academic-score,
        emotional-score: emotional-score,
        social-score: social-score,
        physical-score: physical-score,
        behavioral-score: behavioral-score,
        overall-score: overall-score,
        notes: notes,
        recommendations: recommendations,
        next-assessment-due: (+ block-height (var-get assessment-frequency))
      }
    )

    ;; Update wellness profile
    (map-set wellness-profiles student
      {
        current-overall-score: overall-score,
        status: wellness-status,
        risk-level: risk-level,
        intervention-needed: intervention-needed,
        last-updated: block-height,
        assessor: tx-sender,
        goals: "",
        strengths: "",
        areas-for-improvement: ""
      }
    )

    ;; Update assessment history
    (match (map-get? assessment-history student)
      history (map-set assessment-history student
        {
          total-assessments: (+ (get total-assessments history) u1),
          first-assessment: (get first-assessment history),
          latest-assessment: block-height,
          average-score: (/ (+ (* (get average-score history) (get total-assessments history)) overall-score) (+ (get total-assessments history) u1)),
          trend-direction: (if (> overall-score (get average-score history)) "improving" "declining")
        }
      )
      (map-set assessment-history student
        {
          total-assessments: u1,
          first-assessment: block-height,
          latest-assessment: block-height,
          average-score: overall-score,
          trend-direction: "baseline"
        }
      )
    )

    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

(define-public (update-wellness-goals (student principal) (goals (string-ascii 300)) (strengths (string-ascii 300)) (areas-for-improvement (string-ascii 300)))
  (begin
    (asserts! (is-authorized-assessor student) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? wellness-profiles student)) ERR-STUDENT-NOT-FOUND)
    (match (map-get? wellness-profiles student)
      profile (begin
        (map-set wellness-profiles student
          (merge profile {
            goals: goals,
            strengths: strengths,
            areas-for-improvement: areas-for-improvement,
            last-updated: block-height
          })
        )
        (ok true)
      )
      ERR-STUDENT-NOT-FOUND
    )
  )
)

(define-public (deactivate-student (student principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (match (map-get? students student)
      student-data (begin
        (map-set students student (merge student-data { active: false }))
        (ok true)
      )
      ERR-STUDENT-NOT-FOUND
    )
  )
)

;; Read-only functions
(define-read-only (get-student-profile (student principal))
  (map-get? students student)
)

(define-read-only (get-wellness-profile (student principal))
  (map-get? wellness-profiles student)
)

(define-read-only (get-assessment (student principal) (assessment-id uint))
  (map-get? assessments { student: student, assessment-id: assessment-id })
)

(define-read-only (get-assessment-history (student principal))
  (map-get? assessment-history student)
)

(define-read-only (get-total-students)
  (var-get total-students)
)

(define-read-only (get-next-assessment-id)
  (var-get next-assessment-id)
)

(define-read-only (is-assessment-due (student principal))
  (match (map-get? assessments { student: student, assessment-id: (- (var-get next-assessment-id) u1) })
    assessment (>= block-height (get next-assessment-due assessment))
    true
  )
)

(define-read-only (get-students-needing-intervention)
  ;; This would return a list of students with intervention-needed = true
  ;; For simplicity, returning the contract state
  (var-get total-students)
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Admin functions
(define-public (set-assessment-frequency (new-frequency uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set assessment-frequency new-frequency)
    (ok true)
  )
)

(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)
