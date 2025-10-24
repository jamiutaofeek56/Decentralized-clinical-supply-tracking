;; Cold Chain Monitor Smart Contract
;; Tracks temperature and humidity continuously, alerts on deviations, records handling,
;; verifies patient delivery, and generates audit reports

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-temp (err u103))
(define-constant err-already-delivered (err u104))
(define-constant err-expired (err u105))
(define-constant err-deviation-active (err u106))

;; Temperature thresholds (in tenths of degrees Celsius)
(define-constant temp-min-celsius -800) ;; -80.0C
(define-constant temp-max-celsius 80) ;; 8.0C
(define-constant humidity-min u300) ;; 30%
(define-constant humidity-max u700) ;; 70%

;; Shipment Status
(define-constant status-in-transit u1)
(define-constant status-at-site u2)
(define-constant status-delivered u3)
(define-constant status-compromised u4)

;; Data Variables
(define-data-var shipment-nonce uint u0)
(define-data-var reading-nonce uint u0)
(define-data-var deviation-nonce uint u0)

;; Data Maps

;; Shipment Registry
(define-map shipments
  { shipment-id: uint }
  {
    trial-sponsor: principal,
    investigator-site: principal,
    drug-name: (string-ascii 100),
    batch-number: (string-ascii 50),
    quantity: uint,
    manufacture-date: uint,
    expiration-date: uint,
    status: uint,
    current-location: (string-ascii 100),
    total-readings: uint,
    deviation-count: uint,
    created-at: uint
  }
)

;; Temperature and Humidity Readings
(define-map environmental-readings
  { reading-id: uint }
  {
    shipment-id: uint,
    temperature: int, ;; in tenths of degree Celsius
    humidity: uint, ;; percentage * 10
    location: (string-ascii 100),
    sensor-id: (string-ascii 50),
    timestamp: uint,
    recorded-by: principal
  }
)

;; Readings by shipment
(define-map shipment-readings
  { shipment-id: uint, index: uint }
  { reading-id: uint }
)

;; Deviation Events
(define-map deviations
  { deviation-id: uint }
  {
    shipment-id: uint,
    reading-id: uint,
    deviation-type: (string-ascii 50),
    severity: uint,
    description: (string-ascii 500),
    corrective-action: (optional (string-ascii 500)),
    resolved: bool,
    reported-at: uint,
    resolved-at: (optional uint)
  }
)

;; Handling Events (custody chain)
(define-map handling-events
  { shipment-id: uint, index: uint }
  {
    handler: principal,
    action: (string-ascii 100),
    location: (string-ascii 100),
    timestamp: uint,
    notes: (optional (string-ascii 500))
  }
)

(define-map handling-event-count
  { shipment-id: uint }
  { count: uint }
)

;; Patient Delivery Records
(define-map patient-deliveries
  { shipment-id: uint }
  {
    patient-id: (string-ascii 50),
    administered-by: principal,
    delivery-date: uint,
    dosage: uint,
    administration-notes: (string-ascii 500),
    witnessed-by: (optional principal)
  }
)

;; Audit Trail Access Log
(define-map audit-access-log
  { shipment-id: uint, index: uint }
  {
    accessor: principal,
    access-time: uint,
    purpose: (string-ascii 200)
  }
)

;; Read-only functions

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-reading (reading-id uint))
  (map-get? environmental-readings { reading-id: reading-id })
)

(define-read-only (get-deviation (deviation-id uint))
  (map-get? deviations { deviation-id: deviation-id })
)

(define-read-only (get-patient-delivery (shipment-id uint))
  (map-get? patient-deliveries { shipment-id: shipment-id })
)

(define-read-only (get-handling-event (shipment-id uint) (index uint))
  (map-get? handling-events { shipment-id: shipment-id, index: index })
)

(define-read-only (is-temperature-valid (temp int))
  (and (>= temp temp-min-celsius) (<= temp temp-max-celsius))
)

(define-read-only (is-humidity-valid (humidity uint))
  (and (>= humidity humidity-min) (<= humidity humidity-max))
)

;; Public functions

;; Create new shipment
(define-public (create-shipment
    (investigator-site principal)
    (drug-name (string-ascii 100))
    (batch-number (string-ascii 50))
    (quantity uint)
    (manufacture-date uint)
    (expiration-date uint)
  )
  (let
    (
      (new-shipment-id (+ (var-get shipment-nonce) u1))
    )
    (asserts! (< manufacture-date expiration-date) err-invalid-temp)
    
    (map-set shipments
      { shipment-id: new-shipment-id }
      {
        trial-sponsor: tx-sender,
        investigator-site: investigator-site,
        drug-name: drug-name,
        batch-number: batch-number,
        quantity: quantity,
        manufacture-date: manufacture-date,
        expiration-date: expiration-date,
        status: status-in-transit,
        current-location: "Manufacturing Facility",
        total-readings: u0,
        deviation-count: u0,
        created-at: block-height
      }
    )
    
    ;; Initialize handling event count
    (map-set handling-event-count
      { shipment-id: new-shipment-id }
      { count: u0 }
    )
    
    (var-set shipment-nonce new-shipment-id)
    (ok new-shipment-id)
  )
)

;; Record environmental reading
(define-public (record-reading
    (shipment-id uint)
    (temperature int)
    (humidity uint)
    (location (string-ascii 100))
    (sensor-id (string-ascii 50))
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (new-reading-id (+ (var-get reading-nonce) u1))
      (temp-valid (is-temperature-valid temperature))
      (humidity-valid (is-humidity-valid humidity))
    )
    ;; Check if expired
    (asserts! (< block-height (get expiration-date shipment)) err-expired)
    
    ;; Record reading
    (map-set environmental-readings
      { reading-id: new-reading-id }
      {
        shipment-id: shipment-id,
        temperature: temperature,
        humidity: humidity,
        location: location,
        sensor-id: sensor-id,
        timestamp: block-height,
        recorded-by: tx-sender
      }
    )
    
    ;; Link reading to shipment
    (map-set shipment-readings
      { shipment-id: shipment-id, index: (get total-readings shipment) }
      { reading-id: new-reading-id }
    )
    
    ;; Update shipment
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment {
        total-readings: (+ (get total-readings shipment) u1),
        current-location: location
      })
    )
    
    ;; Create deviation if thresholds exceeded
    (if (or (not temp-valid) (not humidity-valid))
      (begin
        (try! (create-deviation-internal 
          shipment-id 
          new-reading-id 
          temp-valid 
          humidity-valid
        ))
        (ok new-reading-id)
      )
      (ok new-reading-id)
    )
  )
)

;; Internal deviation creation
(define-private (create-deviation-internal 
    (shipment-id uint)
    (reading-id uint)
    (temp-ok bool)
    (humidity-ok bool)
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (new-deviation-id (+ (var-get deviation-nonce) u1))
      (deviation-type (if (not temp-ok) "Temperature Excursion" "Humidity Deviation"))
    )
    (map-set deviations
      { deviation-id: new-deviation-id }
      {
        shipment-id: shipment-id,
        reading-id: reading-id,
        deviation-type: deviation-type,
        severity: u3, ;; High severity
        description: "Environmental conditions exceeded acceptable range",
        corrective-action: none,
        resolved: false,
        reported-at: block-height,
        resolved-at: none
      }
    )
    
    ;; Update shipment deviation count and status
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment {
        deviation-count: (+ (get deviation-count shipment) u1),
        status: status-compromised
      })
    )
    
    (var-set deviation-nonce new-deviation-id)
    (ok new-deviation-id)
  )
)

;; Record handling event
(define-public (record-handling
    (shipment-id uint)
    (action (string-ascii 100))
    (location (string-ascii 100))
    (notes (optional (string-ascii 500)))
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (event-count (default-to { count: u0 } (map-get? handling-event-count { shipment-id: shipment-id })))
      (current-count (get count event-count))
    )
    (map-set handling-events
      { shipment-id: shipment-id, index: current-count }
      {
        handler: tx-sender,
        action: action,
        location: location,
        timestamp: block-height,
        notes: notes
      }
    )
    
    (map-set handling-event-count
      { shipment-id: shipment-id }
      { count: (+ current-count u1) }
    )
    
    (ok true)
  )
)

;; Update shipment status
(define-public (update-shipment-status (shipment-id uint) (new-status uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get trial-sponsor shipment))
      (is-eq tx-sender (get investigator-site shipment))
    ) err-unauthorized)
    
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: new-status })
    )
    
    (ok true)
  )
)

;; Record patient delivery
(define-public (record-patient-delivery
    (shipment-id uint)
    (patient-id (string-ascii 50))
    (dosage uint)
    (administration-notes (string-ascii 500))
    (witnessed-by (optional principal))
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    ;; Only investigator site can record delivery
    (asserts! (is-eq tx-sender (get investigator-site shipment)) err-unauthorized)
    
    ;; Check not already delivered
    (asserts! (is-none (map-get? patient-deliveries { shipment-id: shipment-id })) err-already-delivered)
    
    ;; Check not expired
    (asserts! (< block-height (get expiration-date shipment)) err-expired)
    
    (map-set patient-deliveries
      { shipment-id: shipment-id }
      {
        patient-id: patient-id,
        administered-by: tx-sender,
        delivery-date: block-height,
        dosage: dosage,
        administration-notes: administration-notes,
        witnessed-by: witnessed-by
      }
    )
    
    ;; Update shipment status
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: status-delivered })
    )
    
    (ok true)
  )
)

;; Resolve deviation
(define-public (resolve-deviation
    (deviation-id uint)
    (corrective-action (string-ascii 500))
  )
  (let
    (
      (deviation (unwrap! (map-get? deviations { deviation-id: deviation-id }) err-not-found))
      (shipment (unwrap! (map-get? shipments { shipment-id: (get shipment-id deviation) }) err-not-found))
    )
    ;; Only sponsor or site can resolve
    (asserts! (or
      (is-eq tx-sender (get trial-sponsor shipment))
      (is-eq tx-sender (get investigator-site shipment))
    ) err-unauthorized)
    
    (map-set deviations
      { deviation-id: deviation-id }
      (merge deviation {
        corrective-action: (some corrective-action),
        resolved: true,
        resolved-at: (some block-height)
      })
    )
    
    (ok true)
  )
)

;; Log audit access
(define-public (log-audit-access
    (shipment-id uint)
    (purpose (string-ascii 200))
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (event-count (default-to { count: u0 } (map-get? handling-event-count { shipment-id: shipment-id })))
    )
    (map-set audit-access-log
      { shipment-id: shipment-id, index: (get count event-count) }
      {
        accessor: tx-sender,
        access-time: block-height,
        purpose: purpose
      }
    )
    
    (ok true)
  )
)


;; title: cold-chain-monitor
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

