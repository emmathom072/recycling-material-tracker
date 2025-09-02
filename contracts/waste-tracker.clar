;; Recycling Material Tracking Smart Contract
;; Tracks recyclable materials from collection through processing with purity verification and environmental impact measurement

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))

;; Material types
(define-constant PLASTIC u1)
(define-constant GLASS u2)
(define-constant METAL u3)
(define-constant PAPER u4)
(define-constant ORGANIC u5)

;; Processing stages
(define-constant COLLECTED u1)
(define-constant SORTED u2)
(define-constant PROCESSED u3)
(define-constant RECYCLED u4)

;; Data Variables
(define-data-var next-batch-id uint u1)
(define-data-var next-facility-id uint u1)

;; Maps
(define-map material-batches
  { batch-id: uint }
  {
    material-type: uint,
    weight: uint,
    collection-location: (string-ascii 100),
    collector: principal,
    collection-timestamp: uint,
    current-stage: uint,
    purity-level: uint,
    processor: (optional principal),
    processing-timestamp: (optional uint),
    environmental-impact-score: uint,
    recycling-facility: (optional uint)
  }
)

(define-map recycling-facilities
  { facility-id: uint }
  {
    name: (string-ascii 100),
    operator: principal,
    location: (string-ascii 100),
    capacity: uint,
    certification-level: uint,
    active: bool
  }
)

(define-map facility-operators
  { operator: principal }
  { facility-id: uint }
)

(define-map processing-history
  { batch-id: uint, stage: uint }
  {
    processor: principal,
    timestamp: uint,
    notes: (string-ascii 200),
    quality-score: uint
  }
)

;; Read-only functions
(define-read-only (get-batch-info (batch-id uint))
  (map-get? material-batches { batch-id: batch-id })
)

(define-read-only (get-facility-info (facility-id uint))
  (map-get? recycling-facilities { facility-id: facility-id })
)

(define-read-only (get-processing-record (batch-id uint) (stage uint))
  (map-get? processing-history { batch-id: batch-id, stage: stage })
)

(define-read-only (get-batch-environmental-impact (batch-id uint))
  (match (map-get? material-batches { batch-id: batch-id })
    batch-data (ok (get environmental-impact-score batch-data))
    (err err-not-found)
  )
)

(define-read-only (calculate-total-weight-by-type (material-type uint))
  (ok u0) ;; Simplified - in production would iterate through all batches
)

;; Public functions
(define-public (register-facility (name (string-ascii 100)) (location (string-ascii 100)) (capacity uint) (certification-level uint))
  (let
    ((facility-id (var-get next-facility-id)))
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len location) u0) err-invalid-input)
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (<= certification-level u5) err-invalid-input)
    
    (map-set recycling-facilities
      { facility-id: facility-id }
      {
        name: name,
        operator: tx-sender,
        location: location,
        capacity: capacity,
        certification-level: certification-level,
        active: true
      }
    )
    
    (map-set facility-operators
      { operator: tx-sender }
      { facility-id: facility-id }
    )
    
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

(define-public (collect-material 
  (material-type uint) 
  (weight uint) 
  (location (string-ascii 100)) 
  (purity-level uint))
  (let
    ((batch-id (var-get next-batch-id)))
    (asserts! (and (>= material-type u1) (<= material-type u5)) err-invalid-input)
    (asserts! (> weight u0) err-invalid-input)
    (asserts! (> (len location) u0) err-invalid-input)
    (asserts! (<= purity-level u100) err-invalid-input)
    
    (map-set material-batches
      { batch-id: batch-id }
      {
        material-type: material-type,
        weight: weight,
        collection-location: location,
        collector: tx-sender,
        collection-timestamp: stacks-block-height,
        current-stage: COLLECTED,
        purity-level: purity-level,
        processor: none,
        processing-timestamp: none,
        environmental-impact-score: (calculate-environmental-impact material-type weight purity-level),
        recycling-facility: none
      }
    )
    
    (map-set processing-history
      { batch-id: batch-id, stage: COLLECTED }
      {
        processor: tx-sender,
        timestamp: stacks-block-height,
        notes: "Material collected",
        quality-score: purity-level
      }
    )
    
    (var-set next-batch-id (+ batch-id u1))
    (ok batch-id)
  )
)

(define-public (process-material (batch-id uint) (new-stage uint) (quality-score uint) (notes (string-ascii 200)))
  (let
    ((batch-data (unwrap! (map-get? material-batches { batch-id: batch-id }) err-not-found))
     (current-stage (get current-stage batch-data)))
    
    (asserts! (and (>= new-stage u2) (<= new-stage u4)) err-invalid-input)
    (asserts! (< current-stage new-stage) err-invalid-input)
    (asserts! (<= quality-score u100) err-invalid-input)
    
    ;; Update batch with new stage
    (map-set material-batches
      { batch-id: batch-id }
      (merge batch-data {
        current-stage: new-stage,
        processor: (some tx-sender),
        processing-timestamp: (some stacks-block-height),
        purity-level: quality-score
      })
    )
    
    ;; Record processing history
    (map-set processing-history
      { batch-id: batch-id, stage: new-stage }
      {
        processor: tx-sender,
        timestamp: stacks-block-height,
        notes: notes,
        quality-score: quality-score
      }
    )
    
    (ok true)
  )
)

(define-public (assign-to-facility (batch-id uint) (facility-id uint))
  (let
    ((batch-data (unwrap! (map-get? material-batches { batch-id: batch-id }) err-not-found))
     (facility-data (unwrap! (map-get? recycling-facilities { facility-id: facility-id }) err-not-found))
     (facility-operator (unwrap! (map-get? facility-operators { operator: tx-sender }) err-unauthorized)))
    
    (asserts! (is-eq (get facility-id facility-operator) facility-id) err-unauthorized)
    (asserts! (get active facility-data) err-invalid-input)
    
    (map-set material-batches
      { batch-id: batch-id }
      (merge batch-data {
        recycling-facility: (some facility-id)
      })
    )
    
    (ok true)
  )
)

(define-public (update-purity-verification (batch-id uint) (new-purity uint) (verification-notes (string-ascii 200)))
  (let
    ((batch-data (unwrap! (map-get? material-batches { batch-id: batch-id }) err-not-found)))
    
    (asserts! (<= new-purity u100) err-invalid-input)
    
    (map-set material-batches
      { batch-id: batch-id }
      (merge batch-data {
        purity-level: new-purity,
        environmental-impact-score: (calculate-environmental-impact 
          (get material-type batch-data) 
          (get weight batch-data) 
          new-purity
        )
      })
    )
    
    ;; Record verification in processing history
    (map-set processing-history
      { batch-id: batch-id, stage: (+ (get current-stage batch-data) u100) } ;; Use offset for verification records
      {
        processor: tx-sender,
        timestamp: stacks-block-height,
        notes: verification-notes,
        quality-score: new-purity
      }
    )
    
    (ok true)
  )
)

(define-public (deactivate-facility (facility-id uint))
  (let
    ((facility-data (unwrap! (map-get? recycling-facilities { facility-id: facility-id }) err-not-found))
     (facility-operator (unwrap! (map-get? facility-operators { operator: tx-sender }) err-unauthorized)))
    
    (asserts! (is-eq (get facility-id facility-operator) facility-id) err-unauthorized)
    
    (map-set recycling-facilities
      { facility-id: facility-id }
      (merge facility-data { active: false })
    )
    
    (ok true)
  )
)

;; Private functions
(define-private (calculate-environmental-impact (material-type uint) (weight uint) (purity-level uint))
  (let
    ((base-score (if (is-eq material-type PLASTIC) u50
                 (if (is-eq material-type GLASS) u80
                 (if (is-eq material-type METAL) u90
                 (if (is-eq material-type PAPER) u70
                 u60))))) ;; ORGANIC
     (weight-factor (/ weight u10))
     (purity-bonus (/ purity-level u5)))
    (+ base-score (+ weight-factor purity-bonus))
  )
)

