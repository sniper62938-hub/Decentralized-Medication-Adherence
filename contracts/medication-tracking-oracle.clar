;; medication-tracking-oracle
;; Smart pill bottles and wearable data for medication adherence monitoring
;; This contract handles IoT device data collection, validation, and patient privacy

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-PATIENT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))
(define-constant ERR-DEVICE-NOT-REGISTERED (err u403))
(define-constant ERR-MEDICATION-NOT-FOUND (err u405))
(define-constant MIN-HEART-RATE u40)
(define-constant MAX-HEART-RATE u200)
(define-constant MAX-DOSES-PER-DAY u10)

;; Data structures for patient information
(define-map patients 
  { patient-id: principal }
  { 
    name: (string-utf8 100),
    age: uint,
    registered-at: uint,
    active: bool,
    provider: (optional principal),
    emergency-contact: (optional principal)
  })

;; Smart pill bottle device registry
(define-map pill-bottles
  { device-id: (string-ascii 32), patient-id: principal }
  {
    medication-name: (string-utf8 50),
    dosage-mg: uint,
    frequency-hours: uint,
    total-pills: uint,
    remaining-pills: uint,
    last-opened: uint,
    battery-level: uint,
    is-active: bool
  })

;; Wearable device data
(define-map wearable-devices
  { device-id: (string-ascii 32), patient-id: principal }
  {
    device-type: (string-ascii 20),
    last-sync: uint,
    battery-level: uint,
    is-active: bool,
    data-quality: uint
  })

;; Medication dose tracking
(define-map dose-records
  { patient-id: principal, timestamp: uint, dose-id: uint }
  {
    medication-name: (string-utf8 50),
    expected-time: uint,
    actual-time: uint,
    dosage-taken: uint,
    method: (string-ascii 20), ;; "pill-bottle" or "manual"
    heart-rate-before: (optional uint),
    heart-rate-after: (optional uint),
    side-effects: (optional (string-utf8 200)),
    verified: bool
  })

;; Health metrics from wearables
(define-map health-metrics
  { patient-id: principal, date: uint }
  {
    avg-heart-rate: uint,
    max-heart-rate: uint,
    min-heart-rate: uint,
    steps: uint,
    sleep-hours: uint,
    activity-level: uint, ;; 1-10 scale
    stress-level: uint    ;; 1-10 scale
  })

;; Adherence scoring data
(define-map adherence-scores
  { patient-id: principal, period: uint } ;; period: week number of year
  {
    total-doses-scheduled: uint,
    total-doses-taken: uint,
    on-time-doses: uint,
    late-doses: uint,
    missed-doses: uint,
    score: uint, ;; 0-100
    health-improvement: int ;; can be negative
  })

;; Data variables for system state
(define-data-var next-dose-id uint u1)
(define-data-var total-patients uint u0)
(define-data-var total-devices uint u0)

;; Private helper functions

(define-private (is-authorized-caller (patient-id principal))
  (or 
    (is-eq tx-sender patient-id)
    (is-eq tx-sender CONTRACT-OWNER)
    (match (map-get? patients { patient-id: patient-id })
      patient (match (get provider patient)
        provider-principal (is-eq tx-sender provider-principal)
        false)
      false)))

(define-private (validate-heart-rate (heart-rate uint))
  (and 
    (>= heart-rate MIN-HEART-RATE) 
    (<= heart-rate MAX-HEART-RATE)))

(define-private (calculate-adherence-score 
  (scheduled uint) 
  (taken uint) 
  (on-time uint) 
  (late uint))
  (if (is-eq scheduled u0)
    u0
    (let ((base-score (/ (* taken u100) scheduled))
          (timing-bonus (if (> on-time u0) 
                         (/ (* on-time u20) taken) 
                         u0))
          (late-penalty (if (> late u0) 
                         (/ (* late u10) taken) 
                         u0)))
      (if (>= (+ base-score timing-bonus) late-penalty)
        (- (+ base-score timing-bonus) late-penalty)
        u0))))

(define-private (get-current-week)
  (/ stacks-block-height u1008)) ;; Approximate blocks per week

(define-private (is-valid-device (device-id (string-ascii 32)) (patient-id principal))
  (or 
    (is-some (map-get? pill-bottles { device-id: device-id, patient-id: patient-id }))
    (is-some (map-get? wearable-devices { device-id: device-id, patient-id: patient-id }))))

;; Public functions for patient management

(define-public (register-patient 
  (name (string-utf8 100)) 
  (age uint) 
  (provider (optional principal)) 
  (emergency-contact (optional principal)))
  (begin
    (asserts! (> age u0) ERR-INVALID-DATA)
    (asserts! (<= age u120) ERR-INVALID-DATA)
    (map-set patients 
      { patient-id: tx-sender }
      {
        name: name,
        age: age,
        registered-at: stacks-block-height,
        active: true,
        provider: provider,
        emergency-contact: emergency-contact
      })
    (var-set total-patients (+ (var-get total-patients) u1))
    (ok true)))

(define-public (update-patient-info 
  (name (string-utf8 100)) 
  (provider (optional principal)) 
  (emergency-contact (optional principal)))
  (let ((existing-patient (unwrap! (map-get? patients { patient-id: tx-sender }) ERR-PATIENT-NOT-FOUND)))
    (map-set patients 
      { patient-id: tx-sender }
      (merge existing-patient {
        name: name,
        provider: provider,
        emergency-contact: emergency-contact
      }))
    (ok true)))

;; Device registration functions

(define-public (register-pill-bottle 
  (device-id (string-ascii 32))
  (medication-name (string-utf8 50))
  (dosage-mg uint)
  (frequency-hours uint)
  (total-pills uint))
  (begin
    (asserts! (is-some (map-get? patients { patient-id: tx-sender })) ERR-PATIENT-NOT-FOUND)
    (asserts! (> dosage-mg u0) ERR-INVALID-DATA)
    (asserts! (> frequency-hours u0) ERR-INVALID-DATA)
    (asserts! (<= frequency-hours u24) ERR-INVALID-DATA)
    (asserts! (> total-pills u0) ERR-INVALID-DATA)
    (map-set pill-bottles 
      { device-id: device-id, patient-id: tx-sender }
      {
        medication-name: medication-name,
        dosage-mg: dosage-mg,
        frequency-hours: frequency-hours,
        total-pills: total-pills,
        remaining-pills: total-pills,
        last-opened: u0,
        battery-level: u100,
        is-active: true
      })
    (var-set total-devices (+ (var-get total-devices) u1))
    (ok true)))

(define-public (register-wearable 
  (device-id (string-ascii 32))
  (device-type (string-ascii 20)))
  (begin
    (asserts! (is-some (map-get? patients { patient-id: tx-sender })) ERR-PATIENT-NOT-FOUND)
    (map-set wearable-devices 
      { device-id: device-id, patient-id: tx-sender }
      {
        device-type: device-type,
        last-sync: stacks-block-height,
        battery-level: u100,
        is-active: true,
        data-quality: u100
      })
    (var-set total-devices (+ (var-get total-devices) u1))
    (ok true)))

;; Data recording functions

(define-public (record-dose 
  (device-id (string-ascii 32))
  (medication-name (string-utf8 50))
  (dosage-taken uint)
  (heart-rate-before (optional uint))
  (heart-rate-after (optional uint)))
  (let ((dose-id (var-get next-dose-id))
        (current-time stacks-block-height))
    (asserts! (is-valid-device device-id tx-sender) ERR-DEVICE-NOT-REGISTERED)
    (asserts! (> dosage-taken u0) ERR-INVALID-DATA)
    ;; Validate heart rates if provided
    (asserts! (match heart-rate-before hr (validate-heart-rate hr) true) ERR-INVALID-DATA)
    (asserts! (match heart-rate-after hr (validate-heart-rate hr) true) ERR-INVALID-DATA)
    
    ;; Record the dose
    (map-set dose-records 
      { patient-id: tx-sender, timestamp: current-time, dose-id: dose-id }
      {
        medication-name: medication-name,
        expected-time: current-time, ;; Simplified - in real system would calculate from schedule
        actual-time: current-time,
        dosage-taken: dosage-taken,
        method: "pill-bottle",
        heart-rate-before: heart-rate-before,
        heart-rate-after: heart-rate-after,
        side-effects: none,
        verified: true
      })
    
    ;; Update pill bottle count
    (match (map-get? pill-bottles { device-id: device-id, patient-id: tx-sender })
      bottle-data (map-set pill-bottles 
                    { device-id: device-id, patient-id: tx-sender }
                    (merge bottle-data {
                      remaining-pills: (- (get remaining-pills bottle-data) u1),
                      last-opened: current-time
                    }))
      true)
    
    (var-set next-dose-id (+ dose-id u1))
    (ok dose-id)))

(define-public (record-health-metrics 
  (device-id (string-ascii 32))
  (avg-heart-rate uint)
  (max-heart-rate uint)
  (min-heart-rate uint)
  (steps uint)
  (sleep-hours uint)
  (activity-level uint)
  (stress-level uint))
  (let ((current-date (/ stacks-block-height u144))) ;; Approximate blocks per day
    (asserts! (is-valid-device device-id tx-sender) ERR-DEVICE-NOT-REGISTERED)
    (asserts! (validate-heart-rate avg-heart-rate) ERR-INVALID-DATA)
    (asserts! (validate-heart-rate max-heart-rate) ERR-INVALID-DATA)
    (asserts! (validate-heart-rate min-heart-rate) ERR-INVALID-DATA)
    (asserts! (<= activity-level u10) ERR-INVALID-DATA)
    (asserts! (<= stress-level u10) ERR-INVALID-DATA)
    (asserts! (<= sleep-hours u24) ERR-INVALID-DATA)
    
    (map-set health-metrics 
      { patient-id: tx-sender, date: current-date }
      {
        avg-heart-rate: avg-heart-rate,
        max-heart-rate: max-heart-rate,
        min-heart-rate: min-heart-rate,
        steps: steps,
        sleep-hours: sleep-hours,
        activity-level: activity-level,
        stress-level: stress-level
      })
    
    ;; Update device sync time
    (match (map-get? wearable-devices { device-id: device-id, patient-id: tx-sender })
      device-data (map-set wearable-devices 
                    { device-id: device-id, patient-id: tx-sender }
                    (merge device-data { last-sync: stacks-block-height }))
      true)
    
    (ok true)))

;; Read-only functions for data access

(define-read-only (get-patient-info (patient-id principal))
  (map-get? patients { patient-id: patient-id }))

(define-read-only (get-pill-bottle-info 
  (device-id (string-ascii 32)) 
  (patient-id principal))
  (map-get? pill-bottles { device-id: device-id, patient-id: patient-id }))

(define-read-only (get-dose-record 
  (patient-id principal) 
  (timestamp uint) 
  (dose-id uint))
  (if (is-authorized-caller patient-id)
    (map-get? dose-records { patient-id: patient-id, timestamp: timestamp, dose-id: dose-id })
    none))

(define-read-only (get-health-metrics 
  (patient-id principal) 
  (date uint))
  (if (is-authorized-caller patient-id)
    (map-get? health-metrics { patient-id: patient-id, date: date })
    none))

(define-read-only (get-adherence-score 
  (patient-id principal) 
  (period uint))
  (if (is-authorized-caller patient-id)
    (map-get? adherence-scores { patient-id: patient-id, period: period })
    none))

(define-read-only (get-system-stats)
  {
    total-patients: (var-get total-patients),
    total-devices: (var-get total-devices),
    next-dose-id: (var-get next-dose-id)
  })

