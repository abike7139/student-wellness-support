;; title: Support Services Contract
;; version: 1.0.0
;; summary: Student support service coordination and referral system
;; description: Manages support service providers, referrals, and service delivery tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-SERVICE-NOT-FOUND (err u201))
(define-constant ERR-PROVIDER-NOT-FOUND (err u202))
(define-constant ERR-REFERRAL-EXISTS (err u203))
(define-constant ERR-INVALID-STATUS (err u204))
(define-constant ERR-PROVIDER-EXISTS (err u205))
(define-constant ERR-INVALID-CAPACITY (err u206))
(define-constant ERR-CAPACITY-EXCEEDED (err u207))

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Service categories
(define-constant ACADEMIC-SUPPORT u1)
(define-constant COUNSELING u2)
(define-constant MENTAL-HEALTH u3)
(define-constant TUTORING u4)
(define-constant CAREER-GUIDANCE u5)
(define-constant FAMILY-SUPPORT u6)

;; Referral statuses
(define-constant STATUS-PENDING u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Priority levels
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-URGENT u4)

;; Data structures
(define-map service-providers
  principal
  {
    provider-name: (string-ascii 100),
    service-category: uint,
    contact-info: (string-ascii 200),
    capacity: uint,
    current-load: uint,
    active: bool,
    rating: uint,
    total-referrals: uint,
    successful-outcomes: uint,
    registration-date: uint
  }
)

(define-map services
  uint
  {
    service-id: uint,
    service-name: (string-ascii 100),
    category: uint,
    description: (string-ascii 300),
    provider: principal,
    duration-estimate: uint,
    cost: uint,
    availability: (string-ascii 100),
    requirements: (string-ascii 200)
  }
)

(define-map referrals
  uint
  {
    referral-id: uint,
    student: principal,
    service-id: uint,
    provider: principal,
    referrer: principal,
    status: uint,
    priority: uint,
    created-date: uint,
    start-date: (optional uint),
    end-date: (optional uint),
    notes: (string-ascii 500),
    outcome: (string-ascii 300)
  }
)

(define-map student-service-history
  principal
  {
    total-referrals: uint,
    active-referrals: uint,
    completed-referrals: uint,
    cancelled-referrals: uint,
    success-rate: uint,
    last-service-date: uint,
    current-services: (list 10 uint)
  }
)

(define-map service-outcomes
  uint
  {
    referral-id: uint,
    satisfaction-score: uint,
    effectiveness-score: uint,
    completion-rate: uint,
    follow-up-needed: bool,
    feedback: (string-ascii 400),
    recorded-by: principal,
    recorded-date: uint
  }
)

;; Data variables
(define-data-var next-service-id uint u1)
(define-data-var next-referral-id uint u1)
(define-data-var total-providers uint u0)
(define-data-var total-referrals uint u0)

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-authorized-referrer)
  (or (is-contract-owner)
      (is-some (map-get? service-providers tx-sender)))
)

(define-private (is-service-provider (provider principal))
  (match (map-get? service-providers provider)
    provider-data (get active provider-data)
    false
  )
)

;; Validation functions
(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u6))
)

(define-private (is-valid-status (status uint))
  (and (>= status u1) (<= status u4))
)

(define-private (is-valid-priority (priority uint))
  (and (>= priority u1) (<= priority u4))
)

(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

;; Helper functions
(define-private (calculate-success-rate (successful uint) (total uint))
  (if (> total u0)
    (/ (* successful u100) total)
    u0
  )
)

(define-private (can-accept-referral (provider principal))
  (match (map-get? service-providers provider)
    provider-data (< (get current-load provider-data) (get capacity provider-data))
    false
  )
)

;; Public functions
(define-public (register-service-provider 
  (provider-name (string-ascii 100))
  (service-category uint)
  (contact-info (string-ascii 200))
  (capacity uint)
)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? service-providers tx-sender)) ERR-PROVIDER-EXISTS)
    (asserts! (is-valid-category service-category) ERR-INVALID-STATUS)
    (asserts! (> capacity u0) ERR-INVALID-CAPACITY)
    
    (map-set service-providers tx-sender
      {
        provider-name: provider-name,
        service-category: service-category,
        contact-info: contact-info,
        capacity: capacity,
        current-load: u0,
        active: true,
        rating: u5,
        total-referrals: u0,
        successful-outcomes: u0,
        registration-date: block-height
      }
    )
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok tx-sender)
  )
)

(define-public (add-service
  (service-name (string-ascii 100))
  (category uint)
  (description (string-ascii 300))
  (duration-estimate uint)
  (cost uint)
  (availability (string-ascii 100))
  (requirements (string-ascii 200))
)
  (let (
    (service-id (var-get next-service-id))
  )
    (asserts! (is-service-provider tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-category category) ERR-INVALID-STATUS)
    
    (map-set services service-id
      {
        service-id: service-id,
        service-name: service-name,
        category: category,
        description: description,
        provider: tx-sender,
        duration-estimate: duration-estimate,
        cost: cost,
        availability: availability,
        requirements: requirements
      }
    )
    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

(define-public (create-referral
  (student principal)
  (service-id uint)
  (priority uint)
  (notes (string-ascii 500))
)
  (let (
    (referral-id (var-get next-referral-id))
    (service (unwrap! (map-get? services service-id) ERR-SERVICE-NOT-FOUND))
    (provider (get provider service))
  )
    (asserts! (is-authorized-referrer) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-priority priority) ERR-INVALID-STATUS)
    (asserts! (can-accept-referral provider) ERR-CAPACITY-EXCEEDED)
    
    ;; Create referral
    (map-set referrals referral-id
      {
        referral-id: referral-id,
        student: student,
        service-id: service-id,
        provider: provider,
        referrer: tx-sender,
        status: STATUS-PENDING,
        priority: priority,
        created-date: block-height,
        start-date: none,
        end-date: none,
        notes: notes,
        outcome: ""
      }
    )
    
    ;; Update provider load
    (match (map-get? service-providers provider)
      provider-data (map-set service-providers provider
        (merge provider-data {
          current-load: (+ (get current-load provider-data) u1),
          total-referrals: (+ (get total-referrals provider-data) u1)
        })
      )
      false
    )
    
    ;; Update student history
    (match (map-get? student-service-history student)
      history (map-set student-service-history student
        (merge history {
          total-referrals: (+ (get total-referrals history) u1),
          active-referrals: (+ (get active-referrals history) u1)
        })
      )
      (map-set student-service-history student
        {
          total-referrals: u1,
          active-referrals: u1,
          completed-referrals: u0,
          cancelled-referrals: u0,
          success-rate: u0,
          last-service-date: block-height,
          current-services: (list referral-id)
        }
      )
    )
    
    (var-set next-referral-id (+ referral-id u1))
    (var-set total-referrals (+ (var-get total-referrals) u1))
    (ok referral-id)
  )
)

(define-public (update-referral-status
  (referral-id uint)
  (new-status uint)
  (outcome (string-ascii 300))
)
  (let (
    (referral (unwrap! (map-get? referrals referral-id) ERR-SERVICE-NOT-FOUND))
  )
    (asserts! (or (is-eq tx-sender (get provider referral)) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-status new-status) ERR-INVALID-STATUS)
    
    (map-set referrals referral-id
      (merge referral {
        status: new-status,
        outcome: outcome,
        start-date: (if (is-eq new-status STATUS-ACTIVE) (some block-height) (get start-date referral)),
        end-date: (if (or (is-eq new-status STATUS-COMPLETED) (is-eq new-status STATUS-CANCELLED)) 
                     (some block-height) 
                     (get end-date referral))
      })
    )
    
    ;; Update provider statistics if completed
    (if (is-eq new-status STATUS-COMPLETED)
      (match (map-get? service-providers (get provider referral))
        provider-data (map-set service-providers (get provider referral)
          (merge provider-data {
            current-load: (if (> (get current-load provider-data) u0) 
                            (- (get current-load provider-data) u1) 
                            u0),
            successful-outcomes: (+ (get successful-outcomes provider-data) u1)
          })
        )
        false
      )
      true
    )
    
    (ok true)
  )
)

(define-public (record-service-outcome
  (referral-id uint)
  (satisfaction-score uint)
  (effectiveness-score uint)
  (completion-rate uint)
  (follow-up-needed bool)
  (feedback (string-ascii 400))
)
  (let (
    (referral (unwrap! (map-get? referrals referral-id) ERR-SERVICE-NOT-FOUND))
  )
    (asserts! (or (is-eq tx-sender (get student referral)) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-rating satisfaction-score) ERR-INVALID-STATUS)
    (asserts! (is-valid-rating effectiveness-score) ERR-INVALID-STATUS)
    
    (map-set service-outcomes referral-id
      {
        referral-id: referral-id,
        satisfaction-score: satisfaction-score,
        effectiveness-score: effectiveness-score,
        completion-rate: completion-rate,
        follow-up-needed: follow-up-needed,
        feedback: feedback,
        recorded-by: tx-sender,
        recorded-date: block-height
      }
    )
    (ok true)
  )
)

(define-public (deactivate-provider (provider principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (match (map-get? service-providers provider)
      provider-data (begin
        (map-set service-providers provider (merge provider-data { active: false }))
        (ok true)
      )
      ERR-PROVIDER-NOT-FOUND
    )
  )
)

;; Read-only functions
(define-read-only (get-service-provider (provider principal))
  (map-get? service-providers provider)
)

(define-read-only (get-service (service-id uint))
  (map-get? services service-id)
)

(define-read-only (get-referral (referral-id uint))
  (map-get? referrals referral-id)
)

(define-read-only (get-student-service-history (student principal))
  (map-get? student-service-history student)
)

(define-read-only (get-service-outcome (referral-id uint))
  (map-get? service-outcomes referral-id)
)

(define-read-only (get-total-providers)
  (var-get total-providers)
)

(define-read-only (get-total-referrals)
  (var-get total-referrals)
)

(define-read-only (get-provider-capacity (provider principal))
  (match (map-get? service-providers provider)
    provider-data (some {
      capacity: (get capacity provider-data),
      current-load: (get current-load provider-data),
      available-slots: (- (get capacity provider-data) (get current-load provider-data))
    })
    none
  )
)
(define-read-only (get-provider-performance (provider principal))
  (match (map-get? service-providers provider)
    provider-data (let (
      (success-rate (calculate-success-rate 
                      (get successful-outcomes provider-data) 
                      (get total-referrals provider-data)))
    ) (some {
      total-referrals: (get total-referrals provider-data),
      successful-outcomes: (get successful-outcomes provider-data),
      success-rate: success-rate,
      rating: (get rating provider-data)
    }))
    none
  )
)


;; Admin functions
(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)
