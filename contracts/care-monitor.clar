;; Elderly Care Monitoring Smart Contract - Care Monitor
;; Monitor elderly health metrics, detect emergencies, and alert caregivers automatically

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_PATIENT_NOT_FOUND (err u2))
(define-constant ERR_CAREGIVER_NOT_FOUND (err u3))
(define-constant ERR_INVALID_HEALTH_DATA (err u4))
(define-constant ERR_EMERGENCY_ALREADY_ACTIVE (err u5))
(define-constant ERR_MEDICATION_NOT_FOUND (err u6))
(define-constant ERR_INVALID_CONTACT (err u7))
(define-constant ERR_ALERT_NOT_FOUND (err u8))
(define-constant ERR_DEVICE_OFFLINE (err u9))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u10))

;; Data Variables
(define-data-var next-patient-id uint u1)
(define-data-var next-caregiver-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var next-medication-id uint u1)
(define-data-var emergency-response-active bool false)

;; Data Maps
(define-map Patients
  { patient-id: uint }
  {
    patient-address: principal,
    full-name: (string-ascii 64),
    date-of-birth: uint,
    medical-conditions: (list 5 (string-ascii 32)),
    emergency-contacts: (list 3 principal),
    primary-caregiver: uint,
    monitoring-devices: (list 5 (string-ascii 32)),
    care-plan: (string-ascii 128),
    insurance-info: (string-ascii 64),
    registration-date: uint,
    status: (string-ascii 16)
  }
)

(define-map Caregivers
  { caregiver-id: uint }
  {
    caregiver-address: principal,
    name: (string-ascii 64),
    specialization: (string-ascii 32),
    license-number: (string-ascii 32),
    contact-info: (string-ascii 64),
    assigned-patients: (list 10 uint),
    availability-hours: (string-ascii 32),
    certification-date: uint,
    rating: uint, ;; 1-100
    active: bool
  }
)

(define-map HealthMetrics
  { patient-id: uint, timestamp: uint }
  {
    heart-rate: uint, ;; bpm
    blood-pressure-systolic: uint,
    blood-pressure-diastolic: uint,
    blood-glucose: uint, ;; mg/dl
    body-temperature: uint, ;; fahrenheit * 100
    oxygen-saturation: uint, ;; percentage
    weight: uint, ;; pounds * 10
    activity-level: uint, ;; steps per day
    sleep-duration: uint, ;; hours * 100
    pain-level: uint, ;; 1-10 scale
    mood-score: uint, ;; 1-10 scale
    device-id: (string-ascii 32)
  }
)

(define-map EmergencyAlerts
  { alert-id: uint }
  {
    patient-id: uint,
    alert-type: (string-ascii 32),
    severity-level: uint, ;; 1-10, 10 being most severe
    alert-message: (string-ascii 256),
    triggered-time: uint,
    responding-caregiver: uint,
    family-notified: bool,
    medical-services-contacted: bool,
    resolution-time: uint,
    resolution-notes: (string-ascii 256),
    status: (string-ascii 16)
  }
)

(define-map MedicationSchedule
  { medication-id: uint }
  {
    patient-id: uint,
    medication-name: (string-ascii 64),
    dosage: (string-ascii 32),
    frequency: (string-ascii 32), ;; daily, twice-daily, etc.
    prescribed-by: (string-ascii 64),
    start-date: uint,
    end-date: uint,
    last-taken: uint,
    adherence-rate: uint, ;; percentage
    side-effects: (list 5 (string-ascii 32)),
    active: bool
  }
)

(define-map CaregiverNotes
  { patient-id: uint, note-timestamp: uint }
  {
    caregiver-id: uint,
    note-type: (string-ascii 32), ;; daily-check, incident, medication, etc.
    note-content: (string-ascii 512),
    priority-level: uint, ;; 1-5
    follow-up-required: bool,
    follow-up-date: uint
  }
)

(define-map FamilyNotifications
  { patient-id: uint, notification-id: uint }
  {
    family-member: principal,
    notification-type: (string-ascii 32),
    message: (string-ascii 256),
    sent-time: uint,
    acknowledged: bool,
    priority: uint
  }
)

;; Private Functions
(define-private (is-patient-or-caregiver (patient-id uint) (caller principal))
  (let (
    (patient-data (map-get? Patients { patient-id: patient-id }))
    (caregiver-id (get-caregiver-by-address caller))
  )
    (or 
      (match patient-data
        patient-info (is-eq (get patient-address patient-info) caller)
        false
      )
      (is-some caregiver-id)
      (is-eq caller CONTRACT_OWNER)
    )
  )
)

(define-private (get-caregiver-by-address (caregiver-address principal))
  (fold check-caregiver-address (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) none)
)

(define-private (check-caregiver-address (id uint) (current (optional uint)))
  (if (is-some current)
    current
    (match (map-get? Caregivers { caregiver-id: id })
      caregiver-data (if (is-eq (get caregiver-address caregiver-data) tx-sender)
                        (some id)
                        none)
      none
    )
  )
)

(define-private (assess-health-emergency (heart-rate uint) (blood-pressure-sys uint) (oxygen-sat uint) (temperature uint))
  (let (
    (hr-emergency (or (< heart-rate u50) (> heart-rate u120)))
    (bp-emergency (or (< blood-pressure-sys u90) (> blood-pressure-sys u180)))
    (oxygen-emergency (< oxygen-sat u90))
    (temp-emergency (or (< temperature u9600) (> temperature u10200))) ;; 96F - 102F range
  )
    (or hr-emergency (or bp-emergency (or oxygen-emergency temp-emergency)))
  )
)

(define-private (calculate-health-score (heart-rate uint) (bp-sys uint) (oxygen-sat uint) (activity uint))
  (let (
    (hr-score (if (and (>= heart-rate u60) (<= heart-rate u100)) u25 u10))
    (bp-score (if (and (>= bp-sys u110) (<= bp-sys u140)) u25 u10))
    (oxygen-score (if (>= oxygen-sat u95) u25 u15))
    (activity-score (if (>= activity u5000) u25 u10)) ;; 5000 steps threshold
  )
    (+ hr-score (+ bp-score (+ oxygen-score activity-score)))
  )
)

(define-private (notify-family-members (patient-id uint) (alert-type (string-ascii 32)) (message (string-ascii 256)))
  (let (
    (patient-data (unwrap-panic (map-get? Patients { patient-id: patient-id })))
    (emergency-contacts (get emergency-contacts patient-data))
  )
    ;; This would notify all emergency contacts - simplified for demo
    true
  )
)

;; Public Functions

;; Register Patient
(define-public (register-patient
  (full-name (string-ascii 64))
  (date-of-birth uint)
  (medical-conditions (list 5 (string-ascii 32)))
  (emergency-contacts (list 3 principal))
  (care-plan (string-ascii 128))
  (insurance-info (string-ascii 64))
)
  (let (
    (patient-id (var-get next-patient-id))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (map-set Patients
      { patient-id: patient-id }
      {
        patient-address: tx-sender,
        full-name: full-name,
        date-of-birth: date-of-birth,
        medical-conditions: medical-conditions,
        emergency-contacts: emergency-contacts,
        primary-caregiver: u0,
        monitoring-devices: (list),
        care-plan: care-plan,
        insurance-info: insurance-info,
        registration-date: current-time,
        status: "active"
      }
    )
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Register Caregiver
(define-public (register-caregiver
  (name (string-ascii 64))
  (specialization (string-ascii 32))
  (license-number (string-ascii 32))
  (contact-info (string-ascii 64))
  (availability-hours (string-ascii 32))
)
  (let (
    (caregiver-id (var-get next-caregiver-id))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-some (get-caregiver-by-address tx-sender))) ERR_UNAUTHORIZED)
    (map-set Caregivers
      { caregiver-id: caregiver-id }
      {
        caregiver-address: tx-sender,
        name: name,
        specialization: specialization,
        license-number: license-number,
        contact-info: contact-info,
        assigned-patients: (list),
        availability-hours: availability-hours,
        certification-date: current-time,
        rating: u85, ;; default rating
        active: true
      }
    )
    (var-set next-caregiver-id (+ caregiver-id u1))
    (ok caregiver-id)
  )
)

;; Record Health Metrics
(define-public (record-health-metrics
  (patient-id uint)
  (heart-rate uint)
  (blood-pressure-systolic uint)
  (blood-pressure-diastolic uint)
  (blood-glucose uint)
  (body-temperature uint)
  (oxygen-saturation uint)
  (weight uint)
  (activity-level uint)
  (sleep-duration uint)
  (pain-level uint)
  (mood-score uint)
  (device-id (string-ascii 32))
)
  (let (
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (health-emergency (assess-health-emergency heart-rate blood-pressure-systolic oxygen-saturation body-temperature))
    (health-score (calculate-health-score heart-rate blood-pressure-systolic oxygen-saturation activity-level))
  )
    (asserts! (is-patient-or-caregiver patient-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (<= heart-rate u200) (<= pain-level u10) (<= mood-score u10)) ERR_INVALID_HEALTH_DATA)
    (map-set HealthMetrics
      { patient-id: patient-id, timestamp: current-time }
      {
        heart-rate: heart-rate,
        blood-pressure-systolic: blood-pressure-systolic,
        blood-pressure-diastolic: blood-pressure-diastolic,
        blood-glucose: blood-glucose,
        body-temperature: body-temperature,
        oxygen-saturation: oxygen-saturation,
        weight: weight,
        activity-level: activity-level,
        sleep-duration: sleep-duration,
        pain-level: pain-level,
        mood-score: mood-score,
        device-id: device-id
      }
    )
    ;; Trigger emergency alert if needed and return success
    (begin
      (if health-emergency
        (try! (trigger-emergency-alert patient-id "health-metrics" "Critical health metrics detected" u9))
        u0
      )
      (ok true)
    )
  )
)

;; Trigger Emergency Alert
(define-public (trigger-emergency-alert
  (patient-id uint)
  (alert-type (string-ascii 32))
  (alert-message (string-ascii 256))
  (severity-level uint)
)
  (let (
    (alert-id (var-get next-alert-id))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (patient-data (unwrap! (map-get? Patients { patient-id: patient-id }) ERR_PATIENT_NOT_FOUND))
  )
    (asserts! (is-patient-or-caregiver patient-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= severity-level u10) ERR_INVALID_HEALTH_DATA)
    (map-set EmergencyAlerts
      { alert-id: alert-id }
      {
        patient-id: patient-id,
        alert-type: alert-type,
        severity-level: severity-level,
        alert-message: alert-message,
        triggered-time: current-time,
        responding-caregiver: (get primary-caregiver patient-data),
        family-notified: false,
        medical-services-contacted: (>= severity-level u8),
        resolution-time: u0,
        resolution-notes: "",
        status: "active"
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    ;; Notify family members
    (notify-family-members patient-id alert-type alert-message)
    (ok alert-id)
  )
)

;; Add Medication Schedule
(define-public (add-medication
  (patient-id uint)
  (medication-name (string-ascii 64))
  (dosage (string-ascii 32))
  (frequency (string-ascii 32))
  (prescribed-by (string-ascii 64))
  (duration-days uint)
)
  (let (
    (medication-id (var-get next-medication-id))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (end-time (+ current-time (* duration-days u86400)))
  )
    (asserts! (is-patient-or-caregiver patient-id tx-sender) ERR_UNAUTHORIZED)
    (map-set MedicationSchedule
      { medication-id: medication-id }
      {
        patient-id: patient-id,
        medication-name: medication-name,
        dosage: dosage,
        frequency: frequency,
        prescribed-by: prescribed-by,
        start-date: current-time,
        end-date: end-time,
        last-taken: u0,
        adherence-rate: u100,
        side-effects: (list),
        active: true
      }
    )
    (var-set next-medication-id (+ medication-id u1))
    (ok medication-id)
  )
)

;; Record Medication Taken
(define-public (record-medication-taken (medication-id uint))
  (let (
    (medication-data (unwrap! (map-get? MedicationSchedule { medication-id: medication-id }) ERR_MEDICATION_NOT_FOUND))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (is-patient-or-caregiver (get patient-id medication-data) tx-sender) ERR_UNAUTHORIZED)
    (map-set MedicationSchedule
      { medication-id: medication-id }
      (merge medication-data { last-taken: current-time })
    )
    (ok true)
  )
)

;; Assign Caregiver to Patient
(define-public (assign-caregiver (patient-id uint) (caregiver-id uint))
  (let (
    (patient-data (unwrap! (map-get? Patients { patient-id: patient-id }) ERR_PATIENT_NOT_FOUND))
    (caregiver-data (unwrap! (map-get? Caregivers { caregiver-id: caregiver-id }) ERR_CAREGIVER_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                  (is-eq tx-sender (get patient-address patient-data))) ERR_UNAUTHORIZED)
    (map-set Patients
      { patient-id: patient-id }
      (merge patient-data { primary-caregiver: caregiver-id })
    )
    (ok true)
  )
)

;; Add Caregiver Note
(define-public (add-caregiver-note
  (patient-id uint)
  (note-type (string-ascii 32))
  (note-content (string-ascii 512))
  (priority-level uint)
  (follow-up-required bool)
)
  (let (
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (caregiver-id (unwrap! (get-caregiver-by-address tx-sender) ERR_UNAUTHORIZED))
  )
    (asserts! (is-patient-or-caregiver patient-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= priority-level u5) ERR_INVALID_HEALTH_DATA)
    (map-set CaregiverNotes
      { patient-id: patient-id, note-timestamp: current-time }
      {
        caregiver-id: caregiver-id,
        note-type: note-type,
        note-content: note-content,
        priority-level: priority-level,
        follow-up-required: follow-up-required,
        follow-up-date: (if follow-up-required (+ current-time u86400) u0)
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get Patient Information
(define-read-only (get-patient (patient-id uint))
  (map-get? Patients { patient-id: patient-id })
)

;; Get Caregiver Information
(define-read-only (get-caregiver (caregiver-id uint))
  (map-get? Caregivers { caregiver-id: caregiver-id })
)

;; Get Health Metrics
(define-read-only (get-health-metrics (patient-id uint) (timestamp uint))
  (map-get? HealthMetrics { patient-id: patient-id, timestamp: timestamp })
)

;; Get Emergency Alert
(define-read-only (get-emergency-alert (alert-id uint))
  (map-get? EmergencyAlerts { alert-id: alert-id })
)

;; Get Medication Schedule
(define-read-only (get-medication (medication-id uint))
  (map-get? MedicationSchedule { medication-id: medication-id })
)

;; Get Caregiver Note
(define-read-only (get-caregiver-note (patient-id uint) (timestamp uint))
  (map-get? CaregiverNotes { patient-id: patient-id, note-timestamp: timestamp })
)

;; Get Patient Count
(define-read-only (get-patient-count)
  (- (var-get next-patient-id) u1)
)

;; Get Active Alerts Count
(define-read-only (get-alert-count)
  (- (var-get next-alert-id) u1)
)

;; Check Emergency Response Status
(define-read-only (get-emergency-response-status)
  (var-get emergency-response-active)
)

;; Toggle Emergency Response Mode (Owner Only)
(define-public (toggle-emergency-response)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set emergency-response-active (not (var-get emergency-response-active)))
    (ok (var-get emergency-response-active))
  )
)


;; title: care-monitor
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

