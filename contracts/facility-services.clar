;; Commercial Property Maintenance Smart Contract
;; Manages facility services platform with preventive maintenance, emergency repairs, vendor coordination, and cost tracking

;; Data structures
(define-map properties
  { property-id: uint }
  {
    property-name: (string-ascii 100),
    address: (string-ascii 200),
    property-type: (string-ascii 50),
    owner: principal,
    manager: principal,
    status: (string-ascii 20),
    registered-at: uint
  }
)

(define-map maintenance-schedules
  { schedule-id: uint }
  {
    property-id: uint,
    task-description: (string-ascii 200),
    frequency: (string-ascii 20),
    next-due-date: uint,
    assigned-vendor: (optional principal),
    estimated-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map emergency-repairs
  { repair-id: uint }
  {
    property-id: uint,
    issue-description: (string-ascii 300),
    severity: (string-ascii 20),
    reported-by: principal,
    reported-at: uint,
    assigned-vendor: (optional principal),
    estimated-cost: (optional uint),
    completion-date: (optional uint),
    status: (string-ascii 20)
  }
)

(define-map vendors
  { vendor-id: uint }
  {
    vendor-name: (string-ascii 100),
    contact-info: (string-ascii 200),
    service-types: (string-ascii 200),
    rating: uint,
    hourly-rate: uint,
    availability: (string-ascii 20),
    registered-at: uint
  }
)

(define-map cost-records
  { cost-id: uint }
  {
    property-id: uint,
    service-type: (string-ascii 50),
    vendor-id: (optional uint),
    amount: uint,
    description: (string-ascii 200),
    date: uint,
    category: (string-ascii 30),
    approved-by: principal
  }
)

;; Data variables
(define-data-var next-property-id uint u1)
(define-data-var next-schedule-id uint u1)
(define-data-var next-repair-id uint u1)
(define-data-var next-vendor-id uint u1)
(define-data-var next-cost-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROPERTY-NOT-FOUND (err u101))
(define-constant ERR-SCHEDULE-NOT-FOUND (err u102))
(define-constant ERR-REPAIR-NOT-FOUND (err u103))
(define-constant ERR-VENDOR-NOT-FOUND (err u104))
(define-constant ERR-INVALID-PARAMETERS (err u105))
(define-constant ERR-COST-NOT-FOUND (err u106))

;; Read-only functions
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-maintenance-schedule (schedule-id uint))
  (map-get? maintenance-schedules { schedule-id: schedule-id })
)

(define-read-only (get-emergency-repair (repair-id uint))
  (map-get? emergency-repairs { repair-id: repair-id })
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

(define-read-only (get-cost-record (cost-id uint))
  (map-get? cost-records { cost-id: cost-id })
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Public functions
(define-public (register-property (property-name (string-ascii 100)) (address (string-ascii 200)) (property-type (string-ascii 50)) (owner principal) (manager principal))
  (let
    (
      (property-id (var-get next-property-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set properties
      { property-id: property-id }
      {
        property-name: property-name,
        address: address,
        property-type: property-type,
        owner: owner,
        manager: manager,
        status: "active",
        registered-at: stacks-block-height
      }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (register-vendor (vendor-name (string-ascii 100)) (contact-info (string-ascii 200)) (service-types (string-ascii 200)) (hourly-rate uint))
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (asserts! (> hourly-rate u0) ERR-INVALID-PARAMETERS)
    (map-set vendors
      { vendor-id: vendor-id }
      {
        vendor-name: vendor-name,
        contact-info: contact-info,
        service-types: service-types,
        rating: u0,
        hourly-rate: hourly-rate,
        availability: "available",
        registered-at: stacks-block-height
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

(define-public (create-maintenance-schedule (property-id uint) (task-description (string-ascii 200)) (frequency (string-ascii 20)) (next-due-date uint) (estimated-cost uint))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
      (schedule-id (var-get next-schedule-id))
    )
    (asserts! (or (is-eq tx-sender (get manager property-data)) (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
    (asserts! (> estimated-cost u0) ERR-INVALID-PARAMETERS)
    (map-set maintenance-schedules
      { schedule-id: schedule-id }
      {
        property-id: property-id,
        task-description: task-description,
        frequency: frequency,
        next-due-date: next-due-date,
        assigned-vendor: none,
        estimated-cost: estimated-cost,
        status: "scheduled",
        created-at: stacks-block-height
      }
    )
    (var-set next-schedule-id (+ schedule-id u1))
    (ok schedule-id)
  )
)

(define-public (assign-vendor-to-schedule (schedule-id uint) (vendor-id uint))
  (let
    (
      (schedule-data (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) ERR-SCHEDULE-NOT-FOUND))
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set maintenance-schedules
      { schedule-id: schedule-id }
      (merge schedule-data { assigned-vendor: (some (as-contract tx-sender)), status: "assigned" })
    )
    (ok true)
  )
)

(define-public (report-emergency-repair (property-id uint) (issue-description (string-ascii 300)) (severity (string-ascii 20)))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
      (repair-id (var-get next-repair-id))
    )
    (map-set emergency-repairs
      { repair-id: repair-id }
      {
        property-id: property-id,
        issue-description: issue-description,
        severity: severity,
        reported-by: tx-sender,
        reported-at: stacks-block-height,
        assigned-vendor: none,
        estimated-cost: none,
        completion-date: none,
        status: "reported"
      }
    )
    (var-set next-repair-id (+ repair-id u1))
    (ok repair-id)
  )
)

(define-public (assign-emergency-repair (repair-id uint) (vendor-id uint) (estimated-cost uint))
  (let
    (
      (repair-data (unwrap! (map-get? emergency-repairs { repair-id: repair-id }) ERR-REPAIR-NOT-FOUND))
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> estimated-cost u0) ERR-INVALID-PARAMETERS)
    (map-set emergency-repairs
      { repair-id: repair-id }
      (merge repair-data { 
        assigned-vendor: (some (as-contract tx-sender)),
        estimated-cost: (some estimated-cost),
        status: "assigned"
      })
    )
    (ok true)
  )
)

(define-public (complete-repair (repair-id uint))
  (let
    (
      (repair-data (unwrap! (map-get? emergency-repairs { repair-id: repair-id }) ERR-REPAIR-NOT-FOUND))
    )
    (asserts! (is-some (get assigned-vendor repair-data)) ERR-NOT-AUTHORIZED)
    (map-set emergency-repairs
      { repair-id: repair-id }
      (merge repair-data { 
        completion-date: (some stacks-block-height),
        status: "completed"
      })
    )
    (ok true)
  )
)

(define-public (record-cost (property-id uint) (service-type (string-ascii 50)) (vendor-id (optional uint)) (amount uint) (description (string-ascii 200)) (category (string-ascii 30)))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
      (cost-id (var-get next-cost-id))
    )
    (asserts! (or (is-eq tx-sender (get manager property-data)) (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-PARAMETERS)
    (map-set cost-records
      { cost-id: cost-id }
      {
        property-id: property-id,
        service-type: service-type,
        vendor-id: vendor-id,
        amount: amount,
        description: description,
        date: stacks-block-height,
        category: category,
        approved-by: tx-sender
      }
    )
    (var-set next-cost-id (+ cost-id u1))
    (ok cost-id)
  )
)

(define-public (update-vendor-rating (vendor-id uint) (rating uint))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (<= rating u100) ERR-INVALID-PARAMETERS)
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor-data { rating: rating })
    )
    (ok true)
  )
)

(define-public (update-vendor-availability (vendor-id uint) (availability (string-ascii 20)))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor-data { availability: availability })
    )
    (ok true)
  )
)

(define-public (update-property-status (property-id uint) (new-status (string-ascii 20)))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set properties
      { property-id: property-id }
      (merge property-data { status: new-status })
    )
    (ok true)
  )
)


;; title: facility-services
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

