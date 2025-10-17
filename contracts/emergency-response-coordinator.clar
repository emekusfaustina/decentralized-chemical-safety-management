;; Emergency Response Coordinator Smart Contract
;; Coordinate chemical emergency responses, incident reporting, evacuation plans, and public safety

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_EMERGENCY_NOT_FOUND (err u404))
(define-constant ERR_INVALID_STATUS (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_PRIORITY (err u422))
(define-constant ERR_INVALID_RESPONSE (err u410))

;; Emergency status constants
(define-constant STATUS_REPORTED u1)
(define-constant STATUS_RESPONDING u2)
(define-constant STATUS_CONTAINED u3)
(define-constant STATUS_RESOLVED u4)
(define-constant STATUS_INVESTIGATING u5)

;; Priority levels
(define-constant PRIORITY_LOW u1)
(define-constant PRIORITY_MEDIUM u2)
(define-constant PRIORITY_HIGH u3)
(define-constant PRIORITY_CRITICAL u4)

;; Response types
(define-constant RESPONSE_EVACUATION u1)
(define-constant RESPONSE_CONTAINMENT u2)
(define-constant RESPONSE_MEDICAL u3)
(define-constant RESPONSE_CLEANUP u4)

;; Data Variables
(define-data-var next-emergency-id uint u1)
(define-data-var next-response-id uint u1)
(define-data-var total-emergencies uint u0)
(define-data-var average-response-time uint u0)
(define-data-var active-emergencies uint u0)

;; Data Maps
(define-map emergencies
  { emergency-id: uint }
  {
    incident-type: (string-ascii 100),
    severity: uint,
    location: (string-ascii 200),
    description: (string-ascii 500),
    chemical-involved: (string-ascii 100),
    reported-by: principal,
    status: uint,
    priority: uint,
    reported-at: uint,
    response-time: (optional uint),
    resolved-at: (optional uint)
  }
)

(define-map emergency-responses
  { response-id: uint }
  {
    emergency-id: uint,
    response-type: uint,
    responder: principal,
    response-team: (string-ascii 100),
    action-taken: (string-ascii 500),
    resources-used: (string-ascii 200),
    started-at: uint,
    completed-at: (optional uint),
    effectiveness: (optional uint)
  }
)

(define-map evacuation-plans
  { plan-id: uint }
  {
    emergency-id: uint,
    evacuation-zone: (string-ascii 200),
    affected-population: uint,
    evacuation-routes: (string-ascii 300),
    shelter-locations: (string-ascii 300),
    transportation: (string-ascii 200),
    estimated-duration: uint,
    status: uint,
    created-by: principal,
    created-at: uint
  }
)

(define-map public-notifications
  { notification-id: uint }
  {
    emergency-id: uint,
    message: (string-ascii 500),
    notification-type: (string-ascii 50),
    target-area: (string-ascii 200),
    urgency: uint,
    sent-by: principal,
    sent-at: uint,
    channels-used: (string-ascii 200)
  }
)

(define-map response-resources
  { resource-id: uint }
  {
    resource-type: (string-ascii 100),
    quantity: uint,
    unit: (string-ascii 20),
    location: (string-ascii 200),
    availability: bool,
    assigned-to: (optional uint), ;; emergency-id
    last-updated: uint
  }
)

(define-map performance-metrics
  { metric-id: uint }
  {
    emergency-id: uint,
    response-time: uint,
    containment-time: uint,
    resolution-time: uint,
    casualties: uint,
    environmental-impact: uint,
    cost-estimate: uint,
    effectiveness-score: uint
  }
)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT_OWNER) (is-eq caller tx-sender))
)

(define-private (calculate-response-time (reported-at uint) (response-at uint))
  (if (> response-at reported-at)
    (- response-at reported-at)
    u0
  )
)

(define-private (update-average-response-time (new-time uint))
  (let ((current-avg (var-get average-response-time))
        (total (var-get total-emergencies)))
    (if (> total u0)
      (var-set average-response-time (/ (+ (* current-avg total) new-time) (+ total u1)))
      (var-set average-response-time new-time)
    )
  )
)

;; Public Functions

;; Report emergency
(define-public (report-emergency
  (incident-type (string-ascii 100))
  (severity uint)
  (location (string-ascii 200))
  (description (string-ascii 500))
  (chemical-involved (string-ascii 100))
  (priority uint)
)
  (let (
    (emergency-id (var-get next-emergency-id))
    (current-time stacks-block-height)
  )
    (asserts! (> (len incident-type) u0) ERR_INVALID_STATUS)
    (asserts! (and (>= severity u1) (<= severity u4)) ERR_INVALID_STATUS)
    (asserts! (and (>= priority u1) (<= priority u4)) ERR_INVALID_PRIORITY)
    
    (map-set emergencies
      { emergency-id: emergency-id }
      {
        incident-type: incident-type,
        severity: severity,
        location: location,
        description: description,
        chemical-involved: chemical-involved,
        reported-by: tx-sender,
        status: STATUS_REPORTED,
        priority: priority,
        reported-at: current-time,
        response-time: none,
        resolved-at: none
      }
    )
    
    (var-set next-emergency-id (+ emergency-id u1))
    (var-set total-emergencies (+ (var-get total-emergencies) u1))
    (var-set active-emergencies (+ (var-get active-emergencies) u1))
    
    (ok emergency-id)
  )
)

;; Start emergency response
(define-public (start-response
  (emergency-id uint)
  (response-type uint)
  (response-team (string-ascii 100))
  (action-taken (string-ascii 500))
  (resources-used (string-ascii 200))
)
  (let (
    (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR_EMERGENCY_NOT_FOUND))
    (response-id (var-get next-response-id))
    (current-time stacks-block-height)
    (response-time (calculate-response-time (get reported-at emergency) current-time))
  )
    (asserts! (and (>= response-type u1) (<= response-type u4)) ERR_INVALID_RESPONSE)
    
    ;; Update emergency status
    (map-set emergencies
      { emergency-id: emergency-id }
      (merge emergency {
        status: STATUS_RESPONDING,
        response-time: (some response-time)
      })
    )
    
    ;; Create response record
    (map-set emergency-responses
      { response-id: response-id }
      {
        emergency-id: emergency-id,
        response-type: response-type,
        responder: tx-sender,
        response-team: response-team,
        action-taken: action-taken,
        resources-used: resources-used,
        started-at: current-time,
        completed-at: none,
        effectiveness: none
      }
    )
    
    (var-set next-response-id (+ response-id u1))
    (update-average-response-time response-time)
    
    (ok response-id)
  )
)

;; Create evacuation plan
(define-public (create-evacuation-plan
  (emergency-id uint)
  (evacuation-zone (string-ascii 200))
  (affected-population uint)
  (evacuation-routes (string-ascii 300))
  (shelter-locations (string-ascii 300))
  (transportation (string-ascii 200))
  (estimated-duration uint)
)
  (let (
    (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR_EMERGENCY_NOT_FOUND))
    (plan-id stacks-block-height)
  )
    (asserts! (is-authorized (get reported-by emergency)) ERR_NOT_AUTHORIZED)
    
    (map-set evacuation-plans
      { plan-id: plan-id }
      {
        emergency-id: emergency-id,
        evacuation-zone: evacuation-zone,
        affected-population: affected-population,
        evacuation-routes: evacuation-routes,
        shelter-locations: shelter-locations,
        transportation: transportation,
        estimated-duration: estimated-duration,
        status: u1, ;; Active
        created-by: tx-sender,
        created-at: stacks-block-height
      }
    )
    
    (ok plan-id)
  )
)

;; Send public notification
(define-public (send-public-notification
  (emergency-id uint)
  (message (string-ascii 500))
  (notification-type (string-ascii 50))
  (target-area (string-ascii 200))
  (urgency uint)
  (channels-used (string-ascii 200))
)
  (let (
    (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR_EMERGENCY_NOT_FOUND))
    (notification-id stacks-block-height)
  )
    (asserts! (and (>= urgency u1) (<= urgency u4)) ERR_INVALID_PRIORITY)
    
    (map-set public-notifications
      { notification-id: notification-id }
      {
        emergency-id: emergency-id,
        message: message,
        notification-type: notification-type,
        target-area: target-area,
        urgency: urgency,
        sent-by: tx-sender,
        sent-at: stacks-block-height,
        channels-used: channels-used
      }
    )
    
    (ok notification-id)
  )
)

;; Complete emergency response
(define-public (complete-response
  (response-id uint)
  (effectiveness uint)
)
  (let (
    (response (unwrap! (map-get? emergency-responses { response-id: response-id }) ERR_EMERGENCY_NOT_FOUND))
  )
    (asserts! (is-authorized (get responder response)) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= effectiveness u1) (<= effectiveness u10)) ERR_INVALID_STATUS)
    
    (map-set emergency-responses
      { response-id: response-id }
      (merge response {
        completed-at: (some stacks-block-height),
        effectiveness: (some effectiveness)
      })
    )
    
    (ok true)
  )
)

;; Resolve emergency
(define-public (resolve-emergency
  (emergency-id uint)
  (casualties uint)
  (environmental-impact uint)
  (cost-estimate uint)
)
  (let (
    (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR_EMERGENCY_NOT_FOUND))
    (current-time stacks-block-height)
    (total-time (- current-time (get reported-at emergency)))
  )
    (asserts! (is-authorized (get reported-by emergency)) ERR_NOT_AUTHORIZED)
    
    ;; Update emergency status
    (map-set emergencies
      { emergency-id: emergency-id }
      (merge emergency {
        status: STATUS_RESOLVED,
        resolved-at: (some current-time)
      })
    )
    
    ;; Create performance metrics
    (map-set performance-metrics
      { metric-id: emergency-id }
      {
        emergency-id: emergency-id,
        response-time: (default-to u0 (get response-time emergency)),
        containment-time: (/ total-time u2), ;; Simplified calculation
        resolution-time: total-time,
        casualties: casualties,
        environmental-impact: environmental-impact,
        cost-estimate: cost-estimate,
        effectiveness-score: u8 ;; Default score
      }
    )
    
    (var-set active-emergencies (- (var-get active-emergencies) u1))
    
    (ok true)
  )
)

;; Register emergency resource
(define-public (register-resource
  (resource-type (string-ascii 100))
  (quantity uint)
  (unit (string-ascii 20))
  (location (string-ascii 200))
)
  (let (
    (resource-id stacks-block-height)
  )
    (asserts! (> quantity u0) ERR_INVALID_STATUS)
    
    (map-set response-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        quantity: quantity,
        unit: unit,
        location: location,
        availability: true,
        assigned-to: none,
        last-updated: stacks-block-height
      }
    )
    
    (ok resource-id)
  )
)

;; Assign resource to emergency
(define-public (assign-resource
  (resource-id uint)
  (emergency-id uint)
)
  (let (
    (resource (unwrap! (map-get? response-resources { resource-id: resource-id }) ERR_EMERGENCY_NOT_FOUND))
    (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR_EMERGENCY_NOT_FOUND))
  )
    (asserts! (get availability resource) ERR_INVALID_STATUS)
    
    (map-set response-resources
      { resource-id: resource-id }
      (merge resource {
        availability: false,
        assigned-to: (some emergency-id),
        last-updated: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-emergency-info (emergency-id uint))
  (map-get? emergencies { emergency-id: emergency-id })
)

(define-read-only (get-response-info (response-id uint))
  (map-get? emergency-responses { response-id: response-id })
)

(define-read-only (get-evacuation-plan (plan-id uint))
  (map-get? evacuation-plans { plan-id: plan-id })
)

(define-read-only (get-public-notification (notification-id uint))
  (map-get? public-notifications { notification-id: notification-id })
)

(define-read-only (get-resource-info (resource-id uint))
  (map-get? response-resources { resource-id: resource-id })
)

(define-read-only (get-performance-metrics (metric-id uint))
  (map-get? performance-metrics { metric-id: metric-id })
)

(define-read-only (get-average-response-time)
  (var-get average-response-time)
)

(define-read-only (get-active-emergencies)
  (var-get active-emergencies)
)

(define-read-only (get-total-emergencies)
  (var-get total-emergencies)
)

