;; title: vaccine-reaction-monitor
;; version: 1.0.0
;; summary: Smart contract for monitoring vaccine site reactions and coordinating emergency response
;; description: Observes patients post-vaccination, identifies adverse reactions, documents events, and ensures immunization safety

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PATIENT_NOT_FOUND (err u101))
(define-constant ERR_VACCINATION_NOT_FOUND (err u102))
(define-constant ERR_REACTION_NOT_FOUND (err u103))
(define-constant ERR_OBSERVATION_NOT_FOUND (err u104))
(define-constant ERR_INVALID_SEVERITY (err u105))

;; Reaction severity levels
(define-constant SEVERITY_NONE u0)
(define-constant SEVERITY_MILD u1)
(define-constant SEVERITY_MODERATE u2)
(define-constant SEVERITY_SEVERE u3)
(define-constant SEVERITY_LIFE_THREATENING u4)

;; Observation status
(define-constant STATUS_OBSERVING u1)
(define-constant STATUS_CLEARED u2)
(define-constant STATUS_REACTION_NOTED u3)
(define-constant STATUS_EMERGENCY_RESPONSE u4)

;; Standard observation period (in blocks, approximately 15 minutes)
(define-constant OBSERVATION_PERIOD u150)

;; Data Variables
(define-data-var patient-id-nonce uint u0)
(define-data-var vaccination-id-nonce uint u0)
(define-data-var reaction-id-nonce uint u0)
(define-data-var observation-id-nonce uint u0)
(define-data-var total-reactions uint u0)

;; Data Maps

;; Patient registry
(define-map patients
  { patient-id: uint }
  {
    name: (string-ascii 100),
    date-of-birth: uint,
    allergy-history: (string-ascii 500),
    previous-reactions: uint,
    total-vaccinations: uint,
    registered-at: uint
  }
)

;; Vaccination records
(define-map vaccinations
  { vaccination-id: uint }
  {
    patient-id: uint,
    vaccine-name: (string-ascii 100),
    lot-number: (string-ascii 50),
    administrator: principal,
    administration-site: (string-ascii 50),
    dose-number: uint,
    observation-required: bool,
    administered-at: uint
  }
)

;; Observation sessions
(define-map observations
  { observation-id: uint }
  {
    vaccination-id: uint,
    status: uint,
    observer: principal,
    observation-start: uint,
    observation-end: uint,
    vital-signs-checked: bool,
    notes: (string-ascii 500),
    cleared-at: uint
  }
)

;; Adverse reactions
(define-map reactions
  { reaction-id: uint }
  {
    vaccination-id: uint,
    severity: uint,
    symptoms: (string-ascii 500),
    onset-time: uint,
    response-initiated: bool,
    emergency-services-called: bool,
    treatment-provided: (string-ascii 500),
    vaers-reported: bool,
    documented-by: principal,
    documented-at: uint
  }
)

;; Patient statistics
(define-map patient-statistics
  { patient-id: uint }
  {
    total-vaccines: uint,
    total-reactions: uint,
    severe-reactions: uint,
    last-vaccination-date: uint
  }
)

;; Vaccine safety statistics
(define-map vaccine-statistics
  { vaccine-name: (string-ascii 100) }
  {
    total-administrations: uint,
    total-reactions: uint,
    severe-reactions: uint,
    reaction-rate: uint
  }
)

;; Public Functions

;; Register patient
(define-public (register-patient (name (string-ascii 100)) (date-of-birth uint) (allergy-history (string-ascii 500)))
  (let
    (
      (new-patient-id (+ (var-get patient-id-nonce) u1))
      (current-time block-height)
    )
    
    (map-set patients
      { patient-id: new-patient-id }
      {
        name: name,
        date-of-birth: date-of-birth,
        allergy-history: allergy-history,
        previous-reactions: u0,
        total-vaccinations: u0,
        registered-at: current-time
      }
    )
    
    (map-set patient-statistics
      { patient-id: new-patient-id }
      {
        total-vaccines: u0,
        total-reactions: u0,
        severe-reactions: u0,
        last-vaccination-date: u0
      }
    )
    
    (var-set patient-id-nonce new-patient-id)
    (ok new-patient-id)
  )
)

;; Record vaccination
(define-public (record-vaccination (patient-id uint) (vaccine-name (string-ascii 100)) (lot-number (string-ascii 50)) (administration-site (string-ascii 50)) (dose-number uint) (observation-required bool))
  (let
    (
      (new-vaccination-id (+ (var-get vaccination-id-nonce) u1))
      (current-time block-height)
      (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR_PATIENT_NOT_FOUND))
      (stats (unwrap! (map-get? patient-statistics { patient-id: patient-id }) ERR_PATIENT_NOT_FOUND))
    )
    
    (map-set vaccinations
      { vaccination-id: new-vaccination-id }
      {
        patient-id: patient-id,
        vaccine-name: vaccine-name,
        lot-number: lot-number,
        administrator: tx-sender,
        administration-site: administration-site,
        dose-number: dose-number,
        observation-required: observation-required,
        administered-at: current-time
      }
    )
    
    (map-set patients
      { patient-id: patient-id }
      (merge patient {
        total-vaccinations: (+ (get total-vaccinations patient) u1)
      })
    )
    
    (map-set patient-statistics
      { patient-id: patient-id }
      (merge stats {
        total-vaccines: (+ (get total-vaccines stats) u1),
        last-vaccination-date: current-time
      })
    )
    
    (match (map-get? vaccine-statistics { vaccine-name: vaccine-name })
      vaccine-stats
        (map-set vaccine-statistics
          { vaccine-name: vaccine-name }
          (merge vaccine-stats {
            total-administrations: (+ (get total-administrations vaccine-stats) u1)
          })
        )
      (map-set vaccine-statistics
        { vaccine-name: vaccine-name }
        {
          total-administrations: u1,
          total-reactions: u0,
          severe-reactions: u0,
          reaction-rate: u0
        }
      )
    )
    
    (var-set vaccination-id-nonce new-vaccination-id)
    (ok new-vaccination-id)
  )
)

;; Start observation
(define-public (start-observation (vaccination-id uint) (notes (string-ascii 500)))
  (let
    (
      (new-observation-id (+ (var-get observation-id-nonce) u1))
      (current-time block-height)
      (vaccination (unwrap! (map-get? vaccinations { vaccination-id: vaccination-id }) ERR_VACCINATION_NOT_FOUND))
    )
    
    (map-set observations
      { observation-id: new-observation-id }
      {
        vaccination-id: vaccination-id,
        status: STATUS_OBSERVING,
        observer: tx-sender,
        observation-start: current-time,
        observation-end: (+ current-time OBSERVATION_PERIOD),
        vital-signs-checked: false,
        notes: notes,
        cleared-at: u0
      }
    )
    
    (var-set observation-id-nonce new-observation-id)
    (ok new-observation-id)
  )
)

;; Document adverse reaction
(define-public (document-reaction (vaccination-id uint) (severity uint) (symptoms (string-ascii 500)) (emergency-services-called bool) (treatment-provided (string-ascii 500)))
  (let
    (
      (new-reaction-id (+ (var-get reaction-id-nonce) u1))
      (current-time block-height)
      (vaccination (unwrap! (map-get? vaccinations { vaccination-id: vaccination-id }) ERR_VACCINATION_NOT_FOUND))
      (patient (unwrap! (map-get? patients { patient-id: (get patient-id vaccination) }) ERR_PATIENT_NOT_FOUND))
      (stats (unwrap! (map-get? patient-statistics { patient-id: (get patient-id vaccination) }) ERR_PATIENT_NOT_FOUND))
      (is-severe (>= severity SEVERITY_SEVERE))
    )
    (asserts! (<= severity SEVERITY_LIFE_THREATENING) ERR_INVALID_SEVERITY)
    
    (map-set reactions
      { reaction-id: new-reaction-id }
      {
        vaccination-id: vaccination-id,
        severity: severity,
        symptoms: symptoms,
        onset-time: current-time,
        response-initiated: is-severe,
        emergency-services-called: emergency-services-called,
        treatment-provided: treatment-provided,
        vaers-reported: false,
        documented-by: tx-sender,
        documented-at: current-time
      }
    )
    
    (map-set patients
      { patient-id: (get patient-id vaccination) }
      (merge patient {
        previous-reactions: (+ (get previous-reactions patient) u1)
      })
    )
    
    (map-set patient-statistics
      { patient-id: (get patient-id vaccination) }
      (merge stats {
        total-reactions: (+ (get total-reactions stats) u1),
        severe-reactions: (if is-severe (+ (get severe-reactions stats) u1) (get severe-reactions stats))
      })
    )
    
    (match (map-get? vaccine-statistics { vaccine-name: (get vaccine-name vaccination) })
      vaccine-stats
        (map-set vaccine-statistics
          { vaccine-name: (get vaccine-name vaccination) }
          (merge vaccine-stats {
            total-reactions: (+ (get total-reactions vaccine-stats) u1),
            severe-reactions: (if is-severe (+ (get severe-reactions vaccine-stats) u1) (get severe-reactions vaccine-stats))
          })
        )
      true
    )
    
    (var-set reaction-id-nonce new-reaction-id)
    (var-set total-reactions (+ (var-get total-reactions) u1))
    (ok new-reaction-id)
  )
)

;; Complete observation
(define-public (complete-observation (observation-id uint) (vital-signs-checked bool))
  (let
    (
      (observation (unwrap! (map-get? observations { observation-id: observation-id }) ERR_OBSERVATION_NOT_FOUND))
      (current-time block-height)
    )
    
    (map-set observations
      { observation-id: observation-id }
      (merge observation {
        status: STATUS_CLEARED,
        vital-signs-checked: vital-signs-checked,
        cleared-at: current-time
      })
    )
    (ok true)
  )
)

;; Mark VAERS reported
(define-public (mark-vaers-reported (reaction-id uint))
  (let
    (
      (reaction (unwrap! (map-get? reactions { reaction-id: reaction-id }) ERR_REACTION_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set reactions
      { reaction-id: reaction-id }
      (merge reaction {
        vaers-reported: true
      })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-patient (patient-id uint))
  (ok (map-get? patients { patient-id: patient-id }))
)

(define-read-only (get-vaccination (vaccination-id uint))
  (ok (map-get? vaccinations { vaccination-id: vaccination-id }))
)

(define-read-only (get-observation (observation-id uint))
  (ok (map-get? observations { observation-id: observation-id }))
)

(define-read-only (get-reaction (reaction-id uint))
  (ok (map-get? reactions { reaction-id: reaction-id }))
)

(define-read-only (get-patient-statistics (patient-id uint))
  (ok (map-get? patient-statistics { patient-id: patient-id }))
)

(define-read-only (get-vaccine-statistics (vaccine-name (string-ascii 100)))
  (ok (map-get? vaccine-statistics { vaccine-name: vaccine-name }))
)

(define-read-only (get-total-reactions)
  (ok (var-get total-reactions))
)

(define-read-only (get-patient-count)
  (ok (var-get patient-id-nonce))
)

(define-read-only (get-vaccination-count)
  (ok (var-get vaccination-id-nonce))
)

