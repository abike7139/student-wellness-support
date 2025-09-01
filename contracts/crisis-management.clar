;; title: Crisis Management Contract
;; version: 1.0.0
;; summary: Student crisis prevention, detection, and response system
;; description: Manages crisis alerts, intervention protocols, and emergency response coordination

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-ALERT-NOT-FOUND (err u301))
(define-constant ERR-INVALID-SEVERITY (err u302))
(define-constant ERR-INVALID-STATUS (err u303))
(define-constant ERR-RESPONDER-NOT-FOUND (err u304))
(define-constant ERR-PROTOCOL-NOT-FOUND (err u305))
(define-constant ERR-ALREADY-RESPONDED (err u306))
(define-constant ERR-INVALID-RESPONSE (err u307))

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Crisis severity levels
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MEDIUM u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)

;; Alert status
(define-constant STATUS-OPEN u1)
(define-constant STATUS-ACKNOWLEDGED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-RESOLVED u4)
(define-constant STATUS-ESCALATED u5)

;; Crisis categories
(define-constant MENTAL-HEALTH-CRISIS u1)
(define-constant SAFETY-CONCERN u2)
(define-constant ACADEMIC-FAILURE u3)
(define-constant BEHAVIORAL-INCIDENT u4)
(define-constant FAMILY-CRISIS u5)
(define-constant MEDICAL-EMERGENCY u6)

;; Response types
(define-constant IMMEDIATE-INTERVENTION u1)
(define-constant COUNSELING-REFERRAL u2)
(define-constant FAMILY-CONTACT u3)
(define-constant EMERGENCY-SERVICES u4)
(define-constant ADMIN-NOTIFICATION u5)

;; Data structures
(define-map crisis-alerts
  uint
  {
    alert-id: uint,
    student: principal,
    category: uint,
    severity: uint,
    status: uint,
    description: (string-ascii 500),
    reporter: principal,
    created-date: uint,
    last-updated: uint,
    response-deadline: uint,
    location: (string-ascii 100),
    immediate-action-taken: bool
  }
)

(define-map crisis-responses
  uint
  {
    response-id: uint,
    alert-id: uint,
    responder: principal,
    response-type: uint,
    action-taken: (string-ascii 400),
    outcome: (string-ascii 300),
    response-time: uint,
    follow-up-needed: bool,
    next-steps: (string-ascii 300)
  }
)

(define-map emergency-contacts
  principal
  {
    student: principal,
    primary-contact: (string-ascii 100),
    primary-phone: (string-ascii 20),
    secondary-contact: (string-ascii 100),
    secondary-phone: (string-ascii 20),
    emergency-services: (string-ascii 100),
    medical-info: (string-ascii 200),
    special-instructions: (string-ascii 300)
  }
)

(define-map crisis-protocols
  uint
  {
    protocol-id: uint,
    category: uint,
    severity: uint,
    protocol-name: (string-ascii 100),
    immediate-steps: (string-ascii 400),
    response-time: uint,
    escalation-criteria: (string-ascii 300),
    required-contacts: (string-ascii 200),
    documentation-required: (string-ascii 200)
  }
)

(define-map authorized-responders
  principal
  {
    responder-name: (string-ascii 100),
    role: (string-ascii 50),
    contact-info: (string-ascii 150),
    specializations: (list 5 uint),
    active: bool,
    response-history: uint,
    average-response-time: uint,
    certification-level: uint
  }
)

(define-map student-crisis-history
  principal
  {
    total-alerts: uint,
    resolved-alerts: uint,
    escalated-alerts: uint,
    last-incident-date: uint,
    risk-assessment-score: uint,
    intervention-plan: (string-ascii 400),
    monitoring-frequency: uint,
    assigned-counselor: (optional principal)
  }
)

(define-map alert-timeline
  { alert-id: uint, sequence: uint }
  {
    timestamp: uint,
    event-type: (string-ascii 50),
    description: (string-ascii 200),
    actor: principal,
    system-generated: bool
  }
)

;; Data variables
(define-data-var next-alert-id uint u1)
(define-data-var next-response-id uint u1)
(define-data-var next-protocol-id uint u1)
(define-data-var total-alerts uint u0)
(define-data-var total-responders uint u0)
(define-data-var emergency-threshold uint u3600) ;; 1 hour in seconds

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-authorized-responder)
  (match (map-get? authorized-responders tx-sender)
    responder (get active responder)
    (is-contract-owner)
  )
)

(define-private (can-create-alert (student principal))
  (or (is-contract-owner)
      (is-authorized-responder)
      (is-eq tx-sender student))
)

;; Validation functions
(define-private (is-valid-severity (severity uint))
  (and (>= severity u1) (<= severity u4))
)

(define-private (is-valid-status (status uint))
  (and (>= status u1) (<= status u5))
)

(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u6))
)

(define-private (is-valid-response-type (response-type uint))
  (and (>= response-type u1) (<= response-type u5))
)

;; Helper functions
(define-private (calculate-response-deadline (severity uint))
  (let (
    (base-time block-height)
    (deadline-offset (if (is-eq severity SEVERITY-CRITICAL)
                       u900  ;; 15 minutes
                       (if (is-eq severity SEVERITY-HIGH)
                         u3600  ;; 1 hour
                         (if (is-eq severity SEVERITY-MEDIUM)
                           u7200  ;; 2 hours
                           u14400)))) ;; 4 hours
  )
    (+ base-time deadline-offset)
  )
)

(define-private (is-overdue (deadline uint))
  (> block-height deadline)
)

(define-private (calculate-risk-score (alert-count uint) (escalated-count uint))
  (if (> alert-count u0)
    (let (
      (escalation-rate (/ (* escalated-count u100) alert-count))
      (frequency-factor (if (> alert-count u10) u20 (/ alert-count u2)))
    )
      (+ escalation-rate frequency-factor)
    )
    u0
  )
)
;; Public functions
(define-public (register-responder
  (responder-name (string-ascii 100))
  (role (string-ascii 50))
  (contact-info (string-ascii 150))
  (specializations (list 5 uint))
  (certification-level uint)
)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set authorized-responders tx-sender
      {
        responder-name: responder-name,
        role: role,
        contact-info: contact-info,
        specializations: specializations,
        active: true,
        response-history: u0,
        average-response-time: u0,
        certification-level: certification-level
      }
    )
    (var-set total-responders (+ (var-get total-responders) u1))
    (ok tx-sender)
  )
)

(define-public (create-crisis-alert
  (student principal)
  (category uint)
  (severity uint)
  (description (string-ascii 500))
  (location (string-ascii 100))
  (immediate-action-taken bool)
)
  (let (
    (alert-id (var-get next-alert-id))
    (deadline (calculate-response-deadline severity))
  )
    (asserts! (can-create-alert student) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-category category) ERR-INVALID-SEVERITY)
    (asserts! (is-valid-severity severity) ERR-INVALID-SEVERITY)
    
    ;; Create crisis alert
    (map-set crisis-alerts alert-id
      {
        alert-id: alert-id,
        student: student,
        category: category,
        severity: severity,
        status: STATUS-OPEN,
        description: description,
        reporter: tx-sender,
        created-date: block-height,
        last-updated: block-height,
        response-deadline: deadline,
        location: location,
        immediate-action-taken: immediate-action-taken
      }
    )
    
    ;; Add initial timeline entry
    (map-set alert-timeline { alert-id: alert-id, sequence: u1 }
      {
        timestamp: block-height,
        event-type: "alert-created",
        description: "Crisis alert initiated",
        actor: tx-sender,
        system-generated: false
      }
    )
    
    ;; Update student crisis history
    (match (map-get? student-crisis-history student)
      history (map-set student-crisis-history student
        (merge history {
          total-alerts: (+ (get total-alerts history) u1),
          last-incident-date: block-height,
          risk-assessment-score: (calculate-risk-score 
                                   (+ (get total-alerts history) u1) 
                                   (get escalated-alerts history))
        })
      )
      (map-set student-crisis-history student
        {
          total-alerts: u1,
          resolved-alerts: u0,
          escalated-alerts: u0,
          last-incident-date: block-height,
          risk-assessment-score: u10,
          intervention-plan: "",
          monitoring-frequency: u1,
          assigned-counselor: none
        }
      )
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-alerts (+ (var-get total-alerts) u1))
    (ok alert-id)
  )
)

(define-public (respond-to-alert
  (alert-id uint)
  (response-type uint)
  (action-taken (string-ascii 400))
  (outcome (string-ascii 300))
  (follow-up-needed bool)
  (next-steps (string-ascii 300))
)
  (let (
    (response-id (var-get next-response-id))
    (alert (unwrap! (map-get? crisis-alerts alert-id) ERR-ALERT-NOT-FOUND))
  )
    (asserts! (is-authorized-responder) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-response-type response-type) ERR-INVALID-RESPONSE)
    (asserts! (not (is-eq (get status alert) STATUS-RESOLVED)) ERR-ALREADY-RESPONDED)
    
    ;; Create response record
    (map-set crisis-responses response-id
      {
        response-id: response-id,
        alert-id: alert-id,
        responder: tx-sender,
        response-type: response-type,
        action-taken: action-taken,
        outcome: outcome,
        response-time: (- block-height (get created-date alert)),
        follow-up-needed: follow-up-needed,
        next-steps: next-steps
      }
    )
    
    ;; Update alert status
    (map-set crisis-alerts alert-id
      (merge alert {
        status: STATUS-IN-PROGRESS,
        last-updated: block-height
      })
    )
    
    ;; Add timeline entry
    (map-set alert-timeline { alert-id: alert-id, sequence: u2 }
      {
        timestamp: block-height,
        event-type: "response-init",
        description: "Response initiated",
        actor: tx-sender,
        system-generated: false
      }
    )
    
    ;; Update responder history
    (match (map-get? authorized-responders tx-sender)
      responder-data (map-set authorized-responders tx-sender
        (merge responder-data {
          response-history: (+ (get response-history responder-data) u1)
        })
      )
      false
    )
    
    (var-set next-response-id (+ response-id u1))
    (ok response-id)
  )
)

(define-public (update-alert-status
  (alert-id uint)
  (new-status uint)
  (notes (string-ascii 200))
)
  (let (
    (alert (unwrap! (map-get? crisis-alerts alert-id) ERR-ALERT-NOT-FOUND))
  )
    (asserts! (is-authorized-responder) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-status new-status) ERR-INVALID-STATUS)
    
    (map-set crisis-alerts alert-id
      (merge alert {
        status: new-status,
        last-updated: block-height
      })
    )
    
    ;; Add timeline entry
    (map-set alert-timeline { alert-id: alert-id, sequence: u3 }
      {
        timestamp: block-height,
        event-type: "status-updated",
        description: notes,
        actor: tx-sender,
        system-generated: false
      }
    )
    
    ;; Update student history if resolved
    (if (is-eq new-status STATUS-RESOLVED)
      (match (map-get? student-crisis-history (get student alert))
        history (map-set student-crisis-history (get student alert)
          (merge history {
            resolved-alerts: (+ (get resolved-alerts history) u1)
          })
        )
        false
      )
      true
    )
    
    (ok true)
  )
)

(define-public (add-emergency-contact
  (student principal)
  (primary-contact (string-ascii 100))
  (primary-phone (string-ascii 20))
  (secondary-contact (string-ascii 100))
  (secondary-phone (string-ascii 20))
  (emergency-services (string-ascii 100))
  (medical-info (string-ascii 200))
  (special-instructions (string-ascii 300))
)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set emergency-contacts student
      {
        student: student,
        primary-contact: primary-contact,
        primary-phone: primary-phone,
        secondary-contact: secondary-contact,
        secondary-phone: secondary-phone,
        emergency-services: emergency-services,
        medical-info: medical-info,
        special-instructions: special-instructions
      }
    )
    (ok true)
  )
)

(define-public (create-crisis-protocol
  (category uint)
  (severity uint)
  (protocol-name (string-ascii 100))
  (immediate-steps (string-ascii 400))
  (response-time uint)
  (escalation-criteria (string-ascii 300))
  (required-contacts (string-ascii 200))
  (documentation-required (string-ascii 200))
)
  (let (
    (protocol-id (var-get next-protocol-id))
  )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-category category) ERR-INVALID-SEVERITY)
    (asserts! (is-valid-severity severity) ERR-INVALID-SEVERITY)
    
    (map-set crisis-protocols protocol-id
      {
        protocol-id: protocol-id,
        category: category,
        severity: severity,
        protocol-name: protocol-name,
        immediate-steps: immediate-steps,
        response-time: response-time,
        escalation-criteria: escalation-criteria,
        required-contacts: required-contacts,
        documentation-required: documentation-required
      }
    )
    (var-set next-protocol-id (+ protocol-id u1))
    (ok protocol-id)
  )
)

;; Read-only functions
(define-read-only (get-crisis-alert (alert-id uint))
  (map-get? crisis-alerts alert-id)
)

(define-read-only (get-crisis-response (response-id uint))
  (map-get? crisis-responses response-id)
)

(define-read-only (get-emergency-contacts (student principal))
  (map-get? emergency-contacts student)
)

(define-read-only (get-crisis-protocol (protocol-id uint))
  (map-get? crisis-protocols protocol-id)
)

(define-read-only (get-responder-info (responder principal))
  (map-get? authorized-responders responder)
)

(define-read-only (get-student-crisis-history (student principal))
  (map-get? student-crisis-history student)
)

(define-read-only (get-alert-timeline (alert-id uint) (sequence uint))
  (map-get? alert-timeline { alert-id: alert-id, sequence: sequence })
)

(define-read-only (get-total-alerts)
  (var-get total-alerts)
)

(define-read-only (get-overdue-alerts)
  ;; In a real implementation, this would filter alerts by deadline
  ;; For simplicity, returning total count
  (var-get total-alerts)
)

(define-read-only (get-active-alerts-by-severity (severity uint))
  ;; In a real implementation, this would filter alerts by severity and status
  ;; For simplicity, returning total count
  (var-get total-alerts)
)

(define-read-only (is-high-risk-student (student principal))
  (match (map-get? student-crisis-history student)
    history (> (get risk-assessment-score history) u50)
    false
  )
)

;; Admin functions
(define-public (deactivate-responder (responder principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (match (map-get? authorized-responders responder)
      responder-data (begin
        (map-set authorized-responders responder (merge responder-data { active: false }))
        (ok true)
      )
      ERR-RESPONDER-NOT-FOUND
    )
  )
)

(define-public (set-emergency-threshold (new-threshold uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set emergency-threshold new-threshold)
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

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)
