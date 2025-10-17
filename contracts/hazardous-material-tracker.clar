;; Hazardous Material Tracker Smart Contract
;; Track hazardous chemicals, safety protocols, regulatory compliance, and incident prevention

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_MATERIAL_NOT_FOUND (err u404))
(define-constant ERR_INVALID_STATUS (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INSUFFICIENT_CAPACITY (err u422))
(define-constant ERR_SAFETY_VIOLATION (err u410))

;; Material status constants
(define-constant STATUS_STORED u1)
(define-constant STATUS_IN_USE u2)
(define-constant STATUS_IN_TRANSIT u3)
(define-constant STATUS_DISPOSED u4)
(define-constant STATUS_QUARANTINED u5)

;; Risk level constants
(define-constant RISK_LOW u1)
(define-constant RISK_MEDIUM u2)
(define-constant RISK_HIGH u3)
(define-constant RISK_CRITICAL u4)

;; Data Variables
(define-data-var next-material-id uint u1)
(define-data-var next-incident-id uint u1)
(define-data-var total-materials uint u0)
(define-data-var safety-score uint u100)

;; Data Maps
(define-map hazardous-materials
  { material-id: uint }
  {
    name: (string-ascii 100),
    chemical-formula: (string-ascii 50),
    cas-number: (string-ascii 20),
    quantity: uint,
    unit: (string-ascii 20),
    risk-level: uint,
    status: uint,
    location: (string-ascii 100),
    handler: principal,
    created-at: uint,
    last-updated: uint
  }
)

(define-map safety-protocols
  { protocol-id: uint }
  {
    material-id: uint,
    protocol-type: (string-ascii 50),
    description: (string-ascii 500),
    mandatory: bool,
    compliance-status: bool,
    last-checked: uint,
    next-check-due: uint
  }
)

(define-map regulatory-compliance
  { compliance-id: uint }
  {
    material-id: uint,
    regulation-type: (string-ascii 100),
    authority: (string-ascii 100),
    compliance-status: bool,
    certificate-number: (string-ascii 100),
    expiry-date: uint,
    last-audit: uint
  }
)

(define-map safety-incidents
  { incident-id: uint }
  {
    material-id: uint,
    incident-type: (string-ascii 100),
    severity: uint,
    description: (string-ascii 500),
    location: (string-ascii 100),
    reported-by: principal,
    resolved: bool,
    created-at: uint,
    resolved-at: (optional uint)
  }
)

(define-map safety-documentation
  { doc-id: uint }
  {
    material-id: uint,
    doc-type: (string-ascii 50),
    title: (string-ascii 200),
    hash: (string-ascii 64),
    created-by: principal,
    created-at: uint,
    valid-until: uint
  }
)

;; Private Functions
(define-private (is-authorized (handler principal))
  (or (is-eq handler CONTRACT_OWNER) (is-eq handler tx-sender))
)

(define-private (calculate-safety-score)
  (let ((total-incidents (var-get next-incident-id))
        (resolved-incidents (get-resolved-incidents-count)))
    (if (> total-incidents u0)
      (/ (* resolved-incidents u100) total-incidents)
      u100
    )
  )
)

(define-private (get-resolved-incidents-count)
  ;; Simplified - in real implementation would iterate through incidents
  u0
)

;; Public Functions

;; Register hazardous material
(define-public (register-material
  (name (string-ascii 100))
  (chemical-formula (string-ascii 50))
  (cas-number (string-ascii 20))
  (quantity uint)
  (unit (string-ascii 20))
  (risk-level uint)
  (location (string-ascii 100))
)
  (let (
    (material-id (var-get next-material-id))
    (current-time stacks-block-height)
  )
    (asserts! (> (len name) u0) ERR_INVALID_STATUS)
    (asserts! (> quantity u0) ERR_INSUFFICIENT_CAPACITY)
    (asserts! (and (>= risk-level u1) (<= risk-level u4)) ERR_INVALID_STATUS)
    
    (map-set hazardous-materials
      { material-id: material-id }
      {
        name: name,
        chemical-formula: chemical-formula,
        cas-number: cas-number,
        quantity: quantity,
        unit: unit,
        risk-level: risk-level,
        status: STATUS_STORED,
        location: location,
        handler: tx-sender,
        created-at: current-time,
        last-updated: current-time
      }
    )
    
    (var-set next-material-id (+ material-id u1))
    (var-set total-materials (+ (var-get total-materials) u1))
    
    (ok material-id)
  )
)

;; Update material status
(define-public (update-material-status
  (material-id uint)
  (new-status uint)
  (new-location (string-ascii 100))
)
  (let (
    (material (unwrap! (map-get? hazardous-materials { material-id: material-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get handler material)) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= new-status u1) (<= new-status u5)) ERR_INVALID_STATUS)
    
    (map-set hazardous-materials
      { material-id: material-id }
      (merge material {
        status: new-status,
        location: new-location,
        last-updated: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Create safety protocol
(define-public (create-safety-protocol
  (material-id uint)
  (protocol-type (string-ascii 50))
  (description (string-ascii 500))
  (mandatory bool)
  (check-interval uint)
)
  (let (
    (protocol-id stacks-block-height)
    (material (unwrap! (map-get? hazardous-materials { material-id: material-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get handler material)) ERR_NOT_AUTHORIZED)
    
    (map-set safety-protocols
      { protocol-id: protocol-id }
      {
        material-id: material-id,
        protocol-type: protocol-type,
        description: description,
        mandatory: mandatory,
        compliance-status: false,
        last-checked: stacks-block-height,
        next-check-due: (+ stacks-block-height check-interval)
      }
    )
    
    (ok protocol-id)
  )
)

;; Update protocol compliance
(define-public (update-protocol-compliance
  (protocol-id uint)
  (compliance-status bool)
)
  (let (
    (protocol (unwrap! (map-get? safety-protocols { protocol-id: protocol-id }) ERR_MATERIAL_NOT_FOUND))
    (material (unwrap! (map-get? hazardous-materials { material-id: (get material-id protocol) }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get handler material)) ERR_NOT_AUTHORIZED)
    
    (map-set safety-protocols
      { protocol-id: protocol-id }
      (merge protocol {
        compliance-status: compliance-status,
        last-checked: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Report safety incident
(define-public (report-incident
  (material-id uint)
  (incident-type (string-ascii 100))
  (severity uint)
  (description (string-ascii 500))
  (location (string-ascii 100))
)
  (let (
    (incident-id (var-get next-incident-id))
    (material (unwrap! (map-get? hazardous-materials { material-id: material-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (and (>= severity u1) (<= severity u4)) ERR_INVALID_STATUS)
    
    (map-set safety-incidents
      { incident-id: incident-id }
      {
        material-id: material-id,
        incident-type: incident-type,
        severity: severity,
        description: description,
        location: location,
        reported-by: tx-sender,
        resolved: false,
        created-at: stacks-block-height,
        resolved-at: none
      }
    )
    
    (var-set next-incident-id (+ incident-id u1))
    (var-set safety-score (calculate-safety-score))
    
    (ok incident-id)
  )
)

;; Resolve safety incident
(define-public (resolve-incident
  (incident-id uint)
)
  (let (
    (incident (unwrap! (map-get? safety-incidents { incident-id: incident-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get reported-by incident)) ERR_NOT_AUTHORIZED)
    (asserts! (not (get resolved incident)) ERR_INVALID_STATUS)
    
    (map-set safety-incidents
      { incident-id: incident-id }
      (merge incident {
        resolved: true,
        resolved-at: (some stacks-block-height)
      })
    )
    
    (var-set safety-score (calculate-safety-score))
    
    (ok true)
  )
)

;; Add regulatory compliance record
(define-public (add-compliance-record
  (material-id uint)
  (regulation-type (string-ascii 100))
  (authority (string-ascii 100))
  (certificate-number (string-ascii 100))
  (expiry-date uint)
)
  (let (
    (compliance-id stacks-block-height)
    (material (unwrap! (map-get? hazardous-materials { material-id: material-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get handler material)) ERR_NOT_AUTHORIZED)
    
    (map-set regulatory-compliance
      { compliance-id: compliance-id }
      {
        material-id: material-id,
        regulation-type: regulation-type,
        authority: authority,
        compliance-status: true,
        certificate-number: certificate-number,
        expiry-date: expiry-date,
        last-audit: stacks-block-height
      }
    )
    
    (ok compliance-id)
  )
)

;; Add safety documentation
(define-public (add-safety-document
  (material-id uint)
  (doc-type (string-ascii 50))
  (title (string-ascii 200))
  (doc-hash (string-ascii 64))
  (valid-until uint)
)
  (let (
    (doc-id stacks-block-height)
    (material (unwrap! (map-get? hazardous-materials { material-id: material-id }) ERR_MATERIAL_NOT_FOUND))
  )
    (asserts! (is-authorized (get handler material)) ERR_NOT_AUTHORIZED)
    
    (map-set safety-documentation
      { doc-id: doc-id }
      {
        material-id: material-id,
        doc-type: doc-type,
        title: title,
        hash: doc-hash,
        created-by: tx-sender,
        created-at: stacks-block-height,
        valid-until: valid-until
      }
    )
    
    (ok doc-id)
  )
)

;; Read-only functions

(define-read-only (get-material-info (material-id uint))
  (map-get? hazardous-materials { material-id: material-id })
)

(define-read-only (get-safety-protocol (protocol-id uint))
  (map-get? safety-protocols { protocol-id: protocol-id })
)

(define-read-only (get-compliance-record (compliance-id uint))
  (map-get? regulatory-compliance { compliance-id: compliance-id })
)

(define-read-only (get-incident-info (incident-id uint))
  (map-get? safety-incidents { incident-id: incident-id })
)

(define-read-only (get-safety-document (doc-id uint))
  (map-get? safety-documentation { doc-id: doc-id })
)

(define-read-only (get-safety-score)
  (var-get safety-score)
)

(define-read-only (get-total-materials)
  (var-get total-materials)
)

