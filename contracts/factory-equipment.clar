;; Manufacturing Tool Management Smart Contract
;; Manages factory equipment with maintenance scheduling, calibration tracking, 
;; operator certification, and downtime monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-operator (err u103))
(define-constant err-equipment-in-use (err u104))
(define-constant err-maintenance-overdue (err u105))

;; Data Variables
(define-data-var equipment-counter uint u0)
(define-data-var operator-counter uint u0)

;; Data Maps
(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 50),
    equipment-type: (string-ascii 20),
    status: (string-ascii 15),
    operator-id: (optional uint),
    last-maintenance: uint,
    next-maintenance: uint,
    last-calibration: uint,
    calibration-interval: uint,
    downtime-hours: uint,
    created-at: uint
  }
)

(define-map operators
  { operator-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    certification-level: uint,
    certification-expiry: uint,
    equipment-assigned: (list 10 uint),
    active: bool,
    created-at: uint
  }
)

(define-map maintenance-records
  { record-id: uint }
  {
    equipment-id: uint,
    operator-id: uint,
    maintenance-type: (string-ascii 20),
    completion-date: uint,
    next-scheduled: uint,
    notes: (string-ascii 200),
    cost: uint
  }
)

(define-data-var maintenance-record-counter uint u0)

;; Equipment Management Functions
(define-public (register-equipment (name (string-ascii 50)) (equipment-type (string-ascii 20)) (maintenance-interval uint) (calibration-interval uint))
  (let
    (
      (equipment-id (+ (var-get equipment-counter) u1))
      (current-time burn-block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        equipment-type: equipment-type,
        status: "available",
        operator-id: none,
        last-maintenance: current-time,
        next-maintenance: (+ current-time maintenance-interval),
        last-calibration: current-time,
        calibration-interval: calibration-interval,
        downtime-hours: u0,
        created-at: current-time
      }
    )
    (var-set equipment-counter equipment-id)
    (ok equipment-id)
  )
)

(define-public (update-equipment-status (equipment-id uint) (new-status (string-ascii 15)))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { status: new-status })
    )
    (ok true)
  )
)

;; Operator Management Functions
(define-public (register-operator (operator-address principal) (name (string-ascii 50)) (certification-level uint) (certification-expiry uint))
  (let
    (
      (operator-id (+ (var-get operator-counter) u1))
      (current-time burn-block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set operators
      { operator-id: operator-id }
      {
        address: operator-address,
        name: name,
        certification-level: certification-level,
        certification-expiry: certification-expiry,
        equipment-assigned: (list),
        active: true,
        created-at: current-time
      }
    )
    (var-set operator-counter operator-id)
    (ok operator-id)
  )
)

(define-public (assign-operator-to-equipment (equipment-id uint) (operator-id uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (operator-data (unwrap! (map-get? operators { operator-id: operator-id }) err-not-found))
      (current-time burn-block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active operator-data) err-invalid-operator)
    (asserts! (> (get certification-expiry operator-data) current-time) err-invalid-operator)
    (asserts! (is-eq (get status equipment-data) "available") err-equipment-in-use)
    
    ;; Update equipment with operator assignment
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { 
        operator-id: (some operator-id),
        status: "in-use"
      })
    )
    
    ;; Update operator equipment list
    (map-set operators
      { operator-id: operator-id }
      (merge operator-data {
        equipment-assigned: (unwrap-panic (as-max-len? (append (get equipment-assigned operator-data) equipment-id) u10))
      })
    )
    (ok true)
  )
)

;; Maintenance Functions
(define-public (schedule-maintenance (equipment-id uint) (operator-id uint) (maintenance-type (string-ascii 20)) (scheduled-date uint) (notes (string-ascii 200)) (cost uint))
  (let
    (
      (record-id (+ (var-get maintenance-record-counter) u1))
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (operator-data (unwrap! (map-get? operators { operator-id: operator-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active operator-data) err-invalid-operator)
    
    (map-set maintenance-records
      { record-id: record-id }
      {
        equipment-id: equipment-id,
        operator-id: operator-id,
        maintenance-type: maintenance-type,
        completion-date: scheduled-date,
        next-scheduled: (+ scheduled-date u2592000), ;; 30 days later
        notes: notes,
        cost: cost
      }
    )
    
    ;; Update equipment maintenance dates
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data {
        last-maintenance: scheduled-date,
        next-maintenance: (+ scheduled-date u2592000),
        status: "maintenance"
      })
    )
    
    (var-set maintenance-record-counter record-id)
    (ok record-id)
  )
)

(define-public (complete-maintenance (record-id uint))
  (let
    (
      (maintenance-data (unwrap! (map-get? maintenance-records { record-id: record-id }) err-not-found))
      (equipment-data (unwrap! (map-get? equipment { equipment-id: (get equipment-id maintenance-data) }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    ;; Update equipment status back to available
    (map-set equipment
      { equipment-id: (get equipment-id maintenance-data) }
      (merge equipment-data { status: "available" })
    )
    (ok true)
  )
)

;; Calibration Functions
(define-public (record-calibration (equipment-id uint) (calibration-date uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data {
        last-calibration: calibration-date
      })
    )
    (ok true)
  )
)

;; Downtime Tracking
(define-public (record-downtime (equipment-id uint) (downtime-hours uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data {
        downtime-hours: (+ (get downtime-hours equipment-data) downtime-hours)
      })
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-operator (operator-id uint))
  (map-get? operators { operator-id: operator-id })
)

(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id })
)

(define-read-only (get-equipment-status (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equipment-data (ok (get status equipment-data))
    err-not-found
  )
)

(define-read-only (check-maintenance-due (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equipment-data 
      (let ((current-time burn-block-height))
        (ok (>= current-time (get next-maintenance equipment-data)))
      )
    err-not-found
  )
)

(define-read-only (get-total-equipment-count)
  (ok (var-get equipment-counter))
)

(define-read-only (get-total-operator-count)
  (ok (var-get operator-counter))
)


;; title: factory-equipment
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

