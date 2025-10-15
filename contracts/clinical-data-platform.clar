;; Clinical Data Platform
;; Decentralized clinical trial platform connecting pharma companies with diverse patient populations
;; Enables incentivized patient participation with data quality verification and regulatory compliance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_FUNDS (err u402))
(define-constant ERR_TRIAL_CLOSED (err u410))
(define-constant ERR_NOT_ELIGIBLE (err u411))
(define-constant ERR_ALREADY_ENROLLED (err u412))
(define-constant ERR_DATA_INVALID (err u413))

;; Platform fees and rewards
(define-constant PLATFORM_FEE u500) ;; 5% in basis points
(define-constant BASE_PARTICIPATION_REWARD u50000) ;; 50,000 microSTX
(define-constant MILESTONE_BONUS u25000) ;; 25,000 microSTX
(define-constant DATA_QUALITY_BONUS u15000) ;; 15,000 microSTX

;; Data Variables
(define-data-var next-trial-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-enrollment-id uint u1)
(define-data-var total-platform-fees uint u0)
(define-data-var total-patients-registered uint u0)
(define-data-var total-trials-created uint u0)

;; Clinical Trial Structure
(define-map clinical-trials uint {
  sponsor: principal, ;; Pharmaceutical company
  trial-name: (string-ascii 128),
  indication: (string-ascii 64),
  phase: (string-ascii 16), ;; "Phase I", "Phase II", "Phase III", "Phase IV"
  target-enrollment: uint,
  current-enrollment: uint,
  reward-per-patient: uint,
  trial-duration: uint, ;; in blocks
  inclusion-criteria: (string-ascii 512),
  exclusion-criteria: (string-ascii 512),
  primary-endpoint: (string-ascii 256),
  secondary-endpoints: (string-ascii 512),
  is-active: bool,
  enrollment-open: bool,
  created-at: uint,
  enrollment-deadline: uint,
  total-budget: uint,
  funds-allocated: uint,
  data-points-required: uint,
  compliance-score: uint
})

;; Patient Structure
(define-map patients uint {
  wallet: principal,
  age-range: (string-ascii 16), ;; "18-25", "26-35", etc.
  gender: (string-ascii 8),
  medical-conditions: (string-ascii 256),
  medications: (string-ascii 256),
  location: (string-ascii 64),
  data-quality-score: uint,
  total-trials-completed: uint,
  total-earnings: uint,
  consent-status: bool,
  privacy-preferences: (string-ascii 128),
  registration-date: uint,
  is-active: bool
})

;; Trial Enrollment Structure
(define-map enrollments uint {
  trial-id: uint,
  patient-id: uint,
  enrollment-date: uint,
  completion-status: (string-ascii 32), ;; "enrolled", "active", "completed", "withdrawn"
  data-submissions: uint,
  milestones-completed: uint,
  total-rewards-earned: uint,
  compliance-score: uint,
  adverse-events: uint,
  completion-date: uint,
  final-assessment: (string-ascii 256)
})

;; Data Submission Tracking
(define-map data-submissions { trial-id: uint, patient-id: uint, submission-id: uint } {
  data-hash: (buff 32),
  submission-date: uint,
  data-type: (string-ascii 32), ;; "vitals", "symptoms", "medication", "assessment"
  quality-score: uint,
  verified: bool,
  reward-amount: uint
})

;; Patient Trial History
(define-map patient-trial-history { patient-id: uint, trial-id: uint } {
  enrollment-status: (string-ascii 32),
  participation-score: uint,
  data-quality: uint,
  completion-rate: uint
})

;; Trial Sponsor Profiles
(define-map trial-sponsors principal {
  company-name: (string-ascii 128),
  regulatory-status: (string-ascii 64),
  total-trials: uint,
  success-rate: uint,
  average-payment: uint,
  compliance-rating: uint,
  is-approved: bool
})

;; Milestone Tracking
(define-map trial-milestones uint {
  trial-id: uint,
  milestone-name: (string-ascii 64),
  completion-criteria: (string-ascii 256),
  reward-amount: uint,
  deadline: uint,
  completed-patients: uint
})

;; Data Quality Metrics
(define-map quality-metrics uint {
  patient-id: uint,
  accuracy-score: uint,
  timeliness-score: uint,
  completeness-score: uint,
  consistency-score: uint,
  last-updated: uint
})

;; Private Functions

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount PLATFORM_FEE) u10000)
)

(define-private (is-eligible-for-trial (patient-id uint) (trial-id uint))
  (let (
    (patient-data (unwrap! (map-get? patients patient-id) false))
    (trial-data (unwrap! (map-get? clinical-trials trial-id) false))
  )
    (and 
      (get is-active patient-data)
      (get consent-status patient-data)
      (get enrollment-open trial-data)
      (< (get current-enrollment trial-data) (get target-enrollment trial-data))
    )
  )
)

(define-private (calculate-data-quality-score (accuracy uint) (timeliness uint) (completeness uint))
  (/ (+ accuracy timeliness completeness) u3)
)

(define-private (update-patient-earnings (patient-id uint) (amount uint))
  (let ((patient-data (unwrap! (map-get? patients patient-id) false)))
    (map-set patients patient-id (merge patient-data {
      total-earnings: (+ (get total-earnings patient-data) amount)
    }))
  )
)

;; Public Functions

;; Initialize platform with approved sponsors
(define-public (initialize-platform)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    ;; Set contract owner as initial approved sponsor for testing
    (map-set trial-sponsors tx-sender {
      company-name: "Platform Sponsor",
      regulatory-status: "FDA Approved",
      total-trials: u0,
      success-rate: u8500,
      average-payment: u200000,
      compliance-rating: u9500,
      is-approved: true
    })
    
    (ok true)
  )
)

;; Register a new patient
(define-public (register-patient
  (age-range (string-ascii 16))
  (gender (string-ascii 8))
  (medical-conditions (string-ascii 256))
  (medications (string-ascii 256))
  (location (string-ascii 64))
  (privacy-preferences (string-ascii 128))
)
  (let ((patient-id (var-get next-patient-id)))
    
    (map-set patients patient-id {
      wallet: tx-sender,
      age-range: age-range,
      gender: gender,
      medical-conditions: medical-conditions,
      medications: medications,
      location: location,
      data-quality-score: u7500, ;; Default 75%
      total-trials-completed: u0,
      total-earnings: u0,
      consent-status: true,
      privacy-preferences: privacy-preferences,
      registration-date: block-height,
      is-active: true
    })
    
    ;; Initialize quality metrics
    (map-set quality-metrics patient-id {
      patient-id: patient-id,
      accuracy-score: u7500,
      timeliness-score: u7500,
      completeness-score: u7500,
      consistency-score: u7500,
      last-updated: block-height
    })
    
    (var-set next-patient-id (+ patient-id u1))
    (var-set total-patients-registered (+ (var-get total-patients-registered) u1))
    
    (print {
      event: "patient-registered",
      patient-id: patient-id,
      wallet: tx-sender,
      location: location
    })
    
    (ok patient-id)
  )
)

;; Create a new clinical trial
(define-public (create-clinical-trial
  (trial-name (string-ascii 128))
  (indication (string-ascii 64))
  (phase (string-ascii 16))
  (target-enrollment uint)
  (reward-per-patient uint)
  (trial-duration uint)
  (inclusion-criteria (string-ascii 512))
  (primary-endpoint (string-ascii 256))
  (total-budget uint)
  (enrollment-deadline uint)
)
  (let ((trial-id (var-get next-trial-id)))
    ;; Verify sponsor is approved
    (let ((sponsor-data (map-get? trial-sponsors tx-sender)))
      (asserts! (is-some sponsor-data) ERR_UNAUTHORIZED)
      (asserts! (get is-approved (unwrap! sponsor-data ERR_UNAUTHORIZED)) ERR_UNAUTHORIZED)
    )
    
    (asserts! (> target-enrollment u0) ERR_INVALID_AMOUNT)
    (asserts! (> reward-per-patient u0) ERR_INVALID_AMOUNT)
    (asserts! (> total-budget u0) ERR_INVALID_AMOUNT)
    (asserts! (> enrollment-deadline block-height) ERR_INVALID_AMOUNT)
    
    ;; Transfer trial budget to contract
    (try! (stx-transfer? total-budget tx-sender (as-contract tx-sender)))
    
    (map-set clinical-trials trial-id {
      sponsor: tx-sender,
      trial-name: trial-name,
      indication: indication,
      phase: phase,
      target-enrollment: target-enrollment,
      current-enrollment: u0,
      reward-per-patient: reward-per-patient,
      trial-duration: trial-duration,
      inclusion-criteria: inclusion-criteria,
      exclusion-criteria: "",
      primary-endpoint: primary-endpoint,
      secondary-endpoints: "",
      is-active: true,
      enrollment-open: true,
      created-at: block-height,
      enrollment-deadline: enrollment-deadline,
      total-budget: total-budget,
      funds-allocated: u0,
      data-points-required: u10, ;; Default 10 data points
      compliance-score: u0
    })
    
    (var-set next-trial-id (+ trial-id u1))
    (var-set total-trials-created (+ (var-get total-trials-created) u1))
    
    (print {
      event: "trial-created",
      trial-id: trial-id,
      sponsor: tx-sender,
      indication: indication,
      phase: phase
    })
    
    (ok trial-id)
  )
)

;; Patient enrollment in clinical trial
(define-public (enroll-in-trial (trial-id uint) (patient-id uint))
  (let (
    (trial-data (unwrap! (map-get? clinical-trials trial-id) ERR_NOT_FOUND))
    (patient-data (unwrap! (map-get? patients patient-id) ERR_NOT_FOUND))
    (enrollment-id (var-get next-enrollment-id))
  )
    ;; Verify patient owns the wallet
    (asserts! (is-eq tx-sender (get wallet patient-data)) ERR_UNAUTHORIZED)
    
    ;; Check eligibility
    (asserts! (is-eligible-for-trial patient-id trial-id) ERR_NOT_ELIGIBLE)
    
    ;; Check enrollment deadline
    (asserts! (<= block-height (get enrollment-deadline trial-data)) ERR_TRIAL_CLOSED)
    
    ;; Check if already enrolled
    (asserts! (is-none (map-get? patient-trial-history { patient-id: patient-id, trial-id: trial-id })) ERR_ALREADY_ENROLLED)
    
    ;; Create enrollment record
    (map-set enrollments enrollment-id {
      trial-id: trial-id,
      patient-id: patient-id,
      enrollment-date: block-height,
      completion-status: "enrolled",
      data-submissions: u0,
      milestones-completed: u0,
      total-rewards-earned: u0,
      compliance-score: u10000, ;; Start with perfect score
      adverse-events: u0,
      completion-date: u0,
      final-assessment: ""
    })
    
    ;; Update trial enrollment count
    (map-set clinical-trials trial-id (merge trial-data {
      current-enrollment: (+ (get current-enrollment trial-data) u1)
    }))
    
    ;; Create patient trial history
    (map-set patient-trial-history { patient-id: patient-id, trial-id: trial-id } {
      enrollment-status: "enrolled",
      participation-score: u0,
      data-quality: u0,
      completion-rate: u0
    })
    
    ;; Pay enrollment reward
    (try! (as-contract (stx-transfer? BASE_PARTICIPATION_REWARD tx-sender tx-sender)))
    (update-patient-earnings patient-id BASE_PARTICIPATION_REWARD)
    
    (var-set next-enrollment-id (+ enrollment-id u1))
    
    (print {
      event: "patient-enrolled",
      trial-id: trial-id,
      patient-id: patient-id,
      enrollment-id: enrollment-id
    })
    
    (ok enrollment-id)
  )
)

;; Submit trial data
(define-public (submit-trial-data
  (trial-id uint)
  (patient-id uint)
  (data-hash (buff 32))
  (data-type (string-ascii 32))
)
  (let (
    (patient-data (unwrap! (map-get? patients patient-id) ERR_NOT_FOUND))
    (enrollment-data (unwrap! (map-get? enrollments (var-get next-enrollment-id)) ERR_NOT_FOUND))
    (submission-id (get data-submissions enrollment-data))
  )
    (asserts! (is-eq tx-sender (get wallet patient-data)) ERR_UNAUTHORIZED)
    
    ;; Create data submission record
    (map-set data-submissions { trial-id: trial-id, patient-id: patient-id, submission-id: submission-id } {
      data-hash: data-hash,
      submission-date: block-height,
      data-type: data-type,
      quality-score: u8000, ;; Default quality score
      verified: false,
      reward-amount: DATA_QUALITY_BONUS
    })
    
    ;; Update enrollment data
    (map-set enrollments (var-get next-enrollment-id) (merge enrollment-data {
      data-submissions: (+ submission-id u1)
    }))
    
    ;; Pay data submission reward
    (try! (as-contract (stx-transfer? DATA_QUALITY_BONUS tx-sender (get wallet patient-data))))
    (update-patient-earnings patient-id DATA_QUALITY_BONUS)
    
    (print {
      event: "data-submitted",
      trial-id: trial-id,
      patient-id: patient-id,
      data-type: data-type
    })
    
    (ok true)
  )
)

;; Complete trial participation
(define-public (complete-trial (trial-id uint) (patient-id uint))
  (let (
    (patient-data (unwrap! (map-get? patients patient-id) ERR_NOT_FOUND))
    (enrollment-data (unwrap! (map-get? enrollments (var-get next-enrollment-id)) ERR_NOT_FOUND))
    (trial-data (unwrap! (map-get? clinical-trials trial-id) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get sponsor trial-data)) ERR_UNAUTHORIZED)
    
    ;; Update enrollment status
    (map-set enrollments (var-get next-enrollment-id) (merge enrollment-data {
      completion-status: "completed",
      completion-date: block-height
    }))
    
    ;; Update patient trial history
    (map-set patient-trial-history { patient-id: patient-id, trial-id: trial-id } {
      enrollment-status: "completed",
      participation-score: u10000,
      data-quality: u9000,
      completion-rate: u10000
    })
    
    ;; Pay completion bonus
    (try! (as-contract (stx-transfer? MILESTONE_BONUS tx-sender (get wallet patient-data))))
    (update-patient-earnings patient-id MILESTONE_BONUS)
    
    ;; Update patient statistics
    (map-set patients patient-id (merge patient-data {
      total-trials-completed: (+ (get total-trials-completed patient-data) u1)
    }))
    
    (print {
      event: "trial-completed",
      trial-id: trial-id,
      patient-id: patient-id
    })
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-clinical-trial (trial-id uint))
  (map-get? clinical-trials trial-id)
)

(define-read-only (get-patient (patient-id uint))
  (map-get? patients patient-id)
)

(define-read-only (get-enrollment (enrollment-id uint))
  (map-get? enrollments enrollment-id)
)

(define-read-only (get-patient-trial-history (patient-id uint) (trial-id uint))
  (map-get? patient-trial-history { patient-id: patient-id, trial-id: trial-id })
)

(define-read-only (get-platform-stats)
  {
    total-trials: (- (var-get next-trial-id) u1),
    total-patients: (- (var-get next-patient-id) u1),
    total-enrollments: (- (var-get next-enrollment-id) u1),
    platform-fees: (var-get total-platform-fees),
    patients-registered: (var-get total-patients-registered),
    trials-created: (var-get total-trials-created)
  }
)

(define-read-only (get-sponsor-profile (sponsor principal))
  (map-get? trial-sponsors sponsor)
)

