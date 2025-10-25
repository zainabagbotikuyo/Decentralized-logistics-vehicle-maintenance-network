;; Fleet Maintenance Coordinator Contract
;; Manages vehicle maintenance scheduling, predictions, service coordination, and payments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-maintenance-overdue (err u106))

;; Data Variables
(define-data-var vehicle-count uint u0)
(define-data-var maintenance-record-count uint u0)
(define-data-var service-provider-count uint u0)

;; Maintenance status types
(define-constant status-scheduled u1)
(define-constant status-in-progress u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Data Maps

;; Vehicle registration
(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    vin: (string-ascii 17),
    make: (string-ascii 50),
    model: (string-ascii 50),
    year: uint,
    mileage: uint,
    last-maintenance: uint,
    next-maintenance-due: uint,
    is-active: bool
  }
)

;; Maintenance records
(define-map maintenance-records
  { record-id: uint }
  {
    vehicle-id: uint,
    service-provider: principal,
    maintenance-type: (string-ascii 100),
    scheduled-date: uint,
    completion-date: uint,
    status: uint,
    cost: uint,
    mileage-at-service: uint,
    notes: (string-ascii 500),
    verified: bool
  }
)

;; Service providers
(define-map service-providers
  { provider: principal }
  {
    name: (string-ascii 100),
    rating: uint,
    total-services: uint,
    is-active: bool,
    specializations: (string-ascii 200)
  }
)

;; Predictive maintenance data
(define-map maintenance-predictions
  { vehicle-id: uint }
  {
    predicted-next-service: uint,
    risk-score: uint,
    components-at-risk: (string-ascii 200),
    recommendation: (string-ascii 300)
  }
)

;; Payment escrow
(define-map payment-escrow
  { record-id: uint }
  {
    amount: uint,
    depositor: principal,
    released: bool
  }
)

;; Fleet operator authorizations
(define-map fleet-operators
  { operator: principal }
  { authorized: bool }
)

;; Read-only functions

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id })
)

(define-read-only (get-service-provider (provider principal))
  (map-get? service-providers { provider: provider })
)

(define-read-only (get-maintenance-prediction (vehicle-id uint))
  (map-get? maintenance-predictions { vehicle-id: vehicle-id })
)

(define-read-only (get-payment-escrow (record-id uint))
  (map-get? payment-escrow { record-id: record-id })
)

(define-read-only (get-vehicle-count)
  (ok (var-get vehicle-count))
)

(define-read-only (get-maintenance-record-count)
  (ok (var-get maintenance-record-count))
)

(define-read-only (is-maintenance-overdue (vehicle-id uint) (current-height uint))
  (match (get-vehicle vehicle-id)
    vehicle (ok (> current-height (get next-maintenance-due vehicle)))
    (err err-not-found)
  )
)

;; Public functions

;; Register a new vehicle
(define-public (register-vehicle 
    (vin (string-ascii 17))
    (make (string-ascii 50))
    (model (string-ascii 50))
    (year uint)
    (mileage uint)
  )
  (let
    (
      (new-vehicle-id (+ (var-get vehicle-count) u1))
    )
    (asserts! (is-none (get-vehicle new-vehicle-id)) (err err-already-exists))
    (map-set vehicles
      { vehicle-id: new-vehicle-id }
      {
        owner: tx-sender,
        vin: vin,
        make: make,
        model: model,
        year: year,
        mileage: mileage,
        last-maintenance: stacks-block-height,
        next-maintenance-due: (+ stacks-block-height u4320), ;; ~30 days
        is-active: true
      }
    )
    (var-set vehicle-count new-vehicle-id)
    (ok new-vehicle-id)
  )
)

;; Register service provider
(define-public (register-service-provider
    (name (string-ascii 100))
    (specializations (string-ascii 200))
  )
  (begin
    (asserts! (is-none (get-service-provider tx-sender)) (err err-already-exists))
    (map-set service-providers
      { provider: tx-sender }
      {
        name: name,
        rating: u50, ;; Start with 50/100
        total-services: u0,
        is-active: true,
        specializations: specializations
      }
    )
    (var-set service-provider-count (+ (var-get service-provider-count) u1))
    (ok true)
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance
    (vehicle-id uint)
    (service-provider principal)
    (maintenance-type (string-ascii 100))
    (scheduled-date uint)
    (estimated-cost uint)
  )
  (let
    (
      (vehicle (unwrap! (get-vehicle vehicle-id) (err err-not-found)))
      (provider (unwrap! (get-service-provider service-provider) (err err-not-found)))
      (new-record-id (+ (var-get maintenance-record-count) u1))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    (asserts! (get is-active provider) (err err-invalid-status))
    
    (map-set maintenance-records
      { record-id: new-record-id }
      {
        vehicle-id: vehicle-id,
        service-provider: service-provider,
        maintenance-type: maintenance-type,
        scheduled-date: scheduled-date,
        completion-date: u0,
        status: status-scheduled,
        cost: estimated-cost,
        mileage-at-service: u0,
        notes: "",
        verified: false
      }
    )
    
    (var-set maintenance-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Deposit payment to escrow
(define-public (deposit-payment (record-id uint) (amount uint))
  (let
    (
      (record (unwrap! (get-maintenance-record record-id) (err err-not-found)))
      (vehicle (unwrap! (get-vehicle (get vehicle-id record)) (err err-not-found)))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    (asserts! (>= amount (get cost record)) (err err-insufficient-funds))
    
    (unwrap! (stx-transfer? amount tx-sender (as-contract tx-sender)) (err err-insufficient-funds))
    
    (map-set payment-escrow
      { record-id: record-id }
      {
        amount: amount,
        depositor: tx-sender,
        released: false
      }
    )
    (ok true)
  )
)

;; Complete maintenance and verify
(define-public (complete-maintenance
    (record-id uint)
    (completion-mileage uint)
    (notes (string-ascii 500))
  )
  (let
    (
      (record (unwrap! (get-maintenance-record record-id) (err err-not-found)))
    )
    (asserts! (is-eq (get service-provider record) tx-sender) (err err-unauthorized))
    (asserts! (is-eq (get status record) status-scheduled) (err err-invalid-status))
    
    (map-set maintenance-records
      { record-id: record-id }
      (merge record {
        completion-date: stacks-block-height,
        status: status-completed,
        mileage-at-service: completion-mileage,
        notes: notes,
        verified: false
      })
    )
    
    (ok true)
  )
)

;; Verify maintenance and release payment
(define-public (verify-and-release-payment (record-id uint))
  (let
    (
      (record (unwrap! (get-maintenance-record record-id) (err err-not-found)))
      (vehicle (unwrap! (get-vehicle (get vehicle-id record)) (err err-not-found)))
      (escrow (unwrap! (get-payment-escrow record-id) (err err-not-found)))
      (provider (unwrap! (get-service-provider (get service-provider record)) (err err-not-found)))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    (asserts! (is-eq (get status record) status-completed) (err err-invalid-status))
    (asserts! (not (get released escrow)) (err err-invalid-status))
    
    ;; Release payment
    (unwrap! (as-contract (stx-transfer? (get amount escrow) tx-sender (get service-provider record))) (err err-insufficient-funds))
    
    ;; Update escrow status
    (map-set payment-escrow
      { record-id: record-id }
      (merge escrow { released: true })
    )
    
    ;; Mark as verified
    (map-set maintenance-records
      { record-id: record-id }
      (merge record { verified: true })
    )
    
    ;; Update vehicle maintenance date
    (map-set vehicles
      { vehicle-id: (get vehicle-id record) }
      (merge vehicle {
        last-maintenance: stacks-block-height,
        next-maintenance-due: (+ stacks-block-height u4320),
        mileage: (get mileage-at-service record)
      })
    )
    
    ;; Update provider stats
    (map-set service-providers
      { provider: (get service-provider record) }
      (merge provider {
        total-services: (+ (get total-services provider) u1)
      })
    )
    
    (ok true)
  )
)

;; Update maintenance prediction
(define-public (update-maintenance-prediction
    (vehicle-id uint)
    (predicted-next-service uint)
    (risk-score uint)
    (components-at-risk (string-ascii 200))
    (recommendation (string-ascii 300))
  )
  (let
    (
      (vehicle (unwrap! (get-vehicle vehicle-id) (err err-not-found)))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    
    (map-set maintenance-predictions
      { vehicle-id: vehicle-id }
      {
        predicted-next-service: predicted-next-service,
        risk-score: risk-score,
        components-at-risk: components-at-risk,
        recommendation: recommendation
      }
    )
    (ok true)
  )
)

;; Update vehicle mileage
(define-public (update-vehicle-mileage (vehicle-id uint) (new-mileage uint))
  (let
    (
      (vehicle (unwrap! (get-vehicle vehicle-id) (err err-not-found)))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    (asserts! (>= new-mileage (get mileage vehicle)) (err err-invalid-status))
    
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { mileage: new-mileage })
    )
    (ok true)
  )
)

;; Cancel scheduled maintenance
(define-public (cancel-maintenance (record-id uint))
  (let
    (
      (record (unwrap! (get-maintenance-record record-id) (err err-not-found)))
      (vehicle (unwrap! (get-vehicle (get vehicle-id record)) (err err-not-found)))
    )
    (asserts! (is-eq (get owner vehicle) tx-sender) (err err-unauthorized))
    (asserts! (is-eq (get status record) status-scheduled) (err err-invalid-status))
    
    (map-set maintenance-records
      { record-id: record-id }
      (merge record { status: status-cancelled })
    )
    (ok true)
  )
)

;; Update service provider rating
(define-public (update-provider-rating (provider principal) (new-rating uint))
  (let
    (
      (provider-data (unwrap! (get-service-provider provider) (err err-not-found)))
    )
    (asserts! (is-eq tx-sender contract-owner) (err err-owner-only))
    (asserts! (<= new-rating u100) (err err-invalid-status))
    
    (map-set service-providers
      { provider: provider }
      (merge provider-data { rating: new-rating })
    )
    (ok true)
  )
)

;; title: fleet-maintenance-coordinator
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

