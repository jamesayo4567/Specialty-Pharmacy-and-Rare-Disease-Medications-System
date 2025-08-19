;; Clinical Trials Contract
;; Manages research study enrollment, trial medication distribution, and compliance monitoring

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-TRIAL-NOT-FOUND (err u401))
(define-constant ERR-PARTICIPANT-NOT-FOUND (err u402))
(define-constant ERR-INVALID-INPUT (err u403))
(define-constant ERR-TRIAL-NOT-ACTIVE (err u404))
(define-constant ERR-ENROLLMENT-CLOSED (err u405))
(define-constant ERR-PARTICIPANT-ALREADY-ENROLLED (err u406))
(define-constant ERR-VISIT-NOT-FOUND (err u407))
(define-constant ERR-ADVERSE-EVENT-NOT-FOUND (err u408))
(define-constant ERR-PROTOCOL-VIOLATION (err u409))
(define-constant ERR-INSUFFICIENT-TRIAL-MEDICATION (err u410))

;; Trial Status Constants
(define-constant TRIAL-STATUS-PLANNING u1)
(define-constant TRIAL-STATUS-RECRUITING u2)
(define-constant TRIAL-STATUS-ACTIVE u3)
(define-constant TRIAL-STATUS-SUSPENDED u4)
(define-constant TRIAL-STATUS-COMPLETED u5)
(define-constant TRIAL-STATUS-TERMINATED u6)

;; Participant Status Constants
(define-constant PARTICIPANT-STATUS-SCREENING u1)
(define-constant PARTICIPANT-STATUS-ENROLLED u2)
(define-constant PARTICIPANT-STATUS-ACTIVE u3)
(define-constant PARTICIPANT-STATUS-WITHDRAWN u4)
(define-constant PARTICIPANT-STATUS-COMPLETED u5)

;; Visit Status Constants
(define-constant VISIT-STATUS-SCHEDULED u1)
(define-constant VISIT-STATUS-COMPLETED u2)
(define-constant VISIT-STATUS-MISSED u3)
(define-constant VISIT-STATUS-RESCHEDULED u4)

;; Adverse Event Severity Constants
(define-constant AE-SEVERITY-MILD u1)
(define-constant AE-SEVERITY-MODERATE u2)
(define-constant AE-SEVERITY-SEVERE u3)
(define-constant AE-SEVERITY-LIFE-THREATENING u4)

;; Data Variables
(define-data-var next-trial-id uint u1)
(define-data-var next-participant-id uint u1)
(define-data-var next-visit-id uint u1)
(define-data-var next-adverse-event-id uint u1)
(define-data-var next-dispensing-id uint u1)

;; Data Maps
(define-map clinical-trials
  { trial-id: uint }
  {
    protocol-number: (string-ascii 50),
    title: (string-ascii 200),
    sponsor: (string-ascii 100),
    principal-investigator: principal,
    phase: (string-ascii 20),
    indication: (string-ascii 100),
    target-enrollment: uint,
    current-enrollment: uint,
    status: uint,
    start-date: uint,
    estimated-completion-date: uint,
    actual-completion-date: (optional uint),
    primary-endpoint: (string-ascii 300),
    inclusion-criteria: (string-ascii 500),
    exclusion-criteria: (string-ascii 500)
  }
)

(define-map trial-by-protocol
  { protocol-number: (string-ascii 50) }
  { trial-id: uint }
)

(define-map trial-participants
  { participant-id: uint }
  {
    trial-id: uint,
    patient-id: uint,
    enrollment-date: uint,
    randomization-code: (string-ascii 20),
    treatment-arm: (string-ascii 50),
    status: uint,
    withdrawal-date: (optional uint),
    withdrawal-reason: (optional (string-ascii 200)),
    completion-date: (optional uint),
    investigator-address: principal
  }
)

(define-map participant-by-patient
  { patient-id: uint, trial-id: uint }
  { participant-id: uint }
)

(define-map trial-visits
  { visit-id: uint }
  {
    participant-id: uint,
    visit-number: uint,
    visit-type: (string-ascii 50),
    scheduled-date: uint,
    actual-date: (optional uint),
    status: uint,
    visit-notes: (optional (string-ascii 500)),
    assessments-completed: (list 10 (string-ascii 100)),
    next-visit-date: (optional uint)
  }
)

(define-map trial-medication-inventory
  { trial-id: uint, medication-lot: (string-ascii 50) }
  {
    medication-name: (string-ascii 100),
    strength: (string-ascii 50),
    quantity: uint,
    expiration-date: uint,
    temperature-requirements: (string-ascii 100),
    blinded: bool,
    lot-number: (string-ascii 50),
    received-date: uint
  }
)

(define-map trial-medication-dispensing
  { dispensing-id: uint }
  {
    participant-id: uint,
    visit-id: uint,
    medication-lot: (string-ascii 50),
    quantity-dispensed: uint,
    dispensing-date: uint,
    return-date: (optional uint),
    quantity-returned: (optional uint),
    compliance-rate: (optional uint),
    pharmacist-address: principal,
    dispensing-notes: (optional (string-ascii 300))
  }
)

(define-map adverse-events
  { adverse-event-id: uint }
  {
    participant-id: uint,
    event-description: (string-ascii 300),
    severity: uint,
    onset-date: uint,
    resolution-date: (optional uint),
    serious: bool,
    related-to-study-drug: bool,
    action-taken: (string-ascii 200),
    outcome: (optional (string-ascii 100)),
    reporter-address: principal,
    report-date: uint
  }
)

(define-map protocol-deviations
  { participant-id: uint, deviation-date: uint }
  {
    deviation-type: (string-ascii 100),
    description: (string-ascii 300),
    impact-assessment: (string-ascii 200),
    corrective-action: (string-ascii 200),
    reporter-address: principal,
    report-date: uint
  }
)

;; Authorization Maps
(define-map authorized-investigators
  { investigator: principal }
  { authorized: bool }
)

(define-map authorized-pharmacists
  { pharmacist: principal }
  { authorized: bool }
)

(define-map trial-site-staff
  { staff-member: principal, trial-id: uint }
  { role: (string-ascii 50), authorized: bool }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-authorized-investigator)
  (or
    (is-contract-owner)
    (default-to false (get authorized (map-get? authorized-investigators { investigator: tx-sender })))
  )
)

(define-private (is-authorized-pharmacist)
  (or
    (is-contract-owner)
    (default-to false (get authorized (map-get? authorized-pharmacists { pharmacist: tx-sender })))
  )
)

(define-private (is-trial-staff (trial-id uint))
  (or
    (is-contract-owner)
    (default-to false (get authorized (map-get? trial-site-staff { staff-member: tx-sender, trial-id: trial-id })))
  )
)

(define-private (is-trial-active (trial-id uint))
  (match (map-get? clinical-trials { trial-id: trial-id })
    trial (or (is-eq (get status trial) TRIAL-STATUS-RECRUITING)
              (is-eq (get status trial) TRIAL-STATUS-ACTIVE))
    false
  )
)

(define-private (calculate-compliance-rate (dispensed uint) (returned uint))
  (if (is-eq dispensed u0)
    u0
    (/ (* (- dispensed returned) u100) dispensed)
  )
)

;; Public Functions

;; Authorization Functions
(define-public (add-investigator (investigator principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-investigators { investigator: investigator } { authorized: true }))
  )
)

(define-public (add-trial-pharmacist (pharmacist principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-pharmacists { pharmacist: pharmacist } { authorized: true }))
  )
)

(define-public (add-trial-staff (staff-member principal) (trial-id uint) (role (string-ascii 50)))
  (begin
    (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? clinical-trials { trial-id: trial-id })) ERR-TRIAL-NOT-FOUND)
    (ok (map-set trial-site-staff { staff-member: staff-member, trial-id: trial-id } { role: role, authorized: true }))
  )
)

;; Trial Management Functions
(define-public (create-clinical-trial
  (protocol-number (string-ascii 50))
  (title (string-ascii 200))
  (sponsor (string-ascii 100))
  (phase (string-ascii 20))
  (indication (string-ascii 100))
  (target-enrollment uint)
  (estimated-completion-date uint)
  (primary-endpoint (string-ascii 300))
  (inclusion-criteria (string-ascii 500))
  (exclusion-criteria (string-ascii 500))
)
  (let
    (
      (trial-id (var-get next-trial-id))
    )
    (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
    (asserts! (> (len protocol-number) u0) ERR-INVALID-INPUT)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> target-enrollment u0) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? trial-by-protocol { protocol-number: protocol-number })) ERR-INVALID-INPUT)

    (map-set clinical-trials
      { trial-id: trial-id }
      {
        protocol-number: protocol-number,
        title: title,
        sponsor: sponsor,
        principal-investigator: tx-sender,
        phase: phase,
        indication: indication,
        target-enrollment: target-enrollment,
        current-enrollment: u0,
        status: TRIAL-STATUS-PLANNING,
        start-date: block-height,
        estimated-completion-date: estimated-completion-date,
        actual-completion-date: none,
        primary-endpoint: primary-endpoint,
        inclusion-criteria: inclusion-criteria,
        exclusion-criteria: exclusion-criteria
      }
    )

    (map-set trial-by-protocol
      { protocol-number: protocol-number }
      { trial-id: trial-id }
    )

    (var-set next-trial-id (+ trial-id u1))
    (ok trial-id)
  )
)

(define-public (update-trial-status (trial-id uint) (new-status uint))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) ERR-TRIAL-NOT-FOUND))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status TRIAL-STATUS-TERMINATED) ERR-INVALID-INPUT)

    (ok (map-set clinical-trials
      { trial-id: trial-id }
      (merge trial
        {
          status: new-status,
          actual-completion-date: (if (or (is-eq new-status TRIAL-STATUS-COMPLETED)
                                         (is-eq new-status TRIAL-STATUS-TERMINATED))
            (some block-height)
            none
          )
        }
      )
    ))
  )
)

;; Participant Management Functions
(define-public (enroll-participant
  (trial-id uint)
  (patient-id uint)
  (randomization-code (string-ascii 20))
  (treatment-arm (string-ascii 50))
)
  (let
    (
      (participant-id (var-get next-participant-id))
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) ERR-TRIAL-NOT-FOUND))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-trial-active trial-id) ERR-TRIAL-NOT-ACTIVE)
    (asserts! (< (get current-enrollment trial) (get target-enrollment trial)) ERR-ENROLLMENT-CLOSED)
    (asserts! (is-none (map-get? participant-by-patient { patient-id: patient-id, trial-id: trial-id })) ERR-PARTICIPANT-ALREADY-ENROLLED)

    ;; Enroll participant
    (map-set trial-participants
      { participant-id: participant-id }
      {
        trial-id: trial-id,
        patient-id: patient-id,
        enrollment-date: block-height,
        randomization-code: randomization-code,
        treatment-arm: treatment-arm,
        status: PARTICIPANT-STATUS-ENROLLED,
        withdrawal-date: none,
        withdrawal-reason: none,
        completion-date: none,
        investigator-address: tx-sender
      }
    )

    (map-set participant-by-patient
      { patient-id: patient-id, trial-id: trial-id }
      { participant-id: participant-id }
    )

    ;; Update trial enrollment count
    (map-set clinical-trials
      { trial-id: trial-id }
      (merge trial { current-enrollment: (+ (get current-enrollment trial) u1) })
    )

    (var-set next-participant-id (+ participant-id u1))
    (ok participant-id)
  )
)

(define-public (withdraw-participant
  (participant-id uint)
  (withdrawal-reason (string-ascii 200))
)
  (let
    (
      (participant (unwrap! (map-get? trial-participants { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (trial-id (get trial-id participant))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status participant) PARTICIPANT-STATUS-WITHDRAWN)) ERR-INVALID-INPUT)

    (ok (map-set trial-participants
      { participant-id: participant-id }
      (merge participant
        {
          status: PARTICIPANT-STATUS-WITHDRAWN,
          withdrawal-date: (some block-height),
          withdrawal-reason: (some withdrawal-reason)
        }
      )
    ))
  )
)

;; Visit Management Functions
(define-public (schedule-visit
  (participant-id uint)
  (visit-number uint)
  (visit-type (string-ascii 50))
  (scheduled-date uint)
)
  (let
    (
      (visit-id (var-get next-visit-id))
      (participant (unwrap! (map-get? trial-participants { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (trial-id (get trial-id participant))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (> visit-number u0) ERR-INVALID-INPUT)
    (asserts! (> scheduled-date block-height) ERR-INVALID-INPUT)

    (map-set trial-visits
      { visit-id: visit-id }
      {
        participant-id: participant-id,
        visit-number: visit-number,
        visit-type: visit-type,
        scheduled-date: scheduled-date,
        actual-date: none,
        status: VISIT-STATUS-SCHEDULED,
        visit-notes: none,
        assessments-completed: (list),
        next-visit-date: none
      }
    )

    (var-set next-visit-id (+ visit-id u1))
    (ok visit-id)
  )
)

(define-public (complete-visit
  (visit-id uint)
  (visit-notes (string-ascii 500))
  (assessments-completed (list 10 (string-ascii 100)))
  (next-visit-date (optional uint))
)
  (let
    (
      (visit (unwrap! (map-get? trial-visits { visit-id: visit-id }) ERR-VISIT-NOT-FOUND))
      (participant (unwrap-panic (map-get? trial-participants { participant-id: (get participant-id visit) })))
      (trial-id (get trial-id participant))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status visit) VISIT-STATUS-SCHEDULED) ERR-INVALID-INPUT)

    (ok (map-set trial-visits
      { visit-id: visit-id }
      (merge visit
        {
          actual-date: (some block-height),
          status: VISIT-STATUS-COMPLETED,
          visit-notes: (some visit-notes),
          assessments-completed: assessments-completed,
          next-visit-date: next-visit-date
        }
      )
    ))
  )
)

;; Medication Management Functions
(define-public (add-trial-medication
  (trial-id uint)
  (medication-lot (string-ascii 50))
  (medication-name (string-ascii 100))
  (strength (string-ascii 50))
  (quantity uint)
  (expiration-date uint)
  (temperature-requirements (string-ascii 100))
  (blinded bool)
  (lot-number (string-ascii 50))
)
  (begin
    (asserts! (is-authorized-pharmacist) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? clinical-trials { trial-id: trial-id })) ERR-TRIAL-NOT-FOUND)
    (asserts! (> quantity u0) ERR-INVALID-INPUT)
    (asserts! (> expiration-date block-height) ERR-INVALID-INPUT)

    (ok (map-set trial-medication-inventory
      { trial-id: trial-id, medication-lot: medication-lot }
      {
        medication-name: medication-name,
        strength: strength,
        quantity: quantity,
        expiration-date: expiration-date,
        temperature-requirements: temperature-requirements,
        blinded: blinded,
        lot-number: lot-number,
        received-date: block-height
      }
    ))
  )
)

(define-public (dispense-trial-medication
  (participant-id uint)
  (visit-id uint)
  (medication-lot (string-ascii 50))
  (quantity-dispensed uint)
  (dispensing-notes (optional (string-ascii 300)))
)
  (let
    (
      (dispensing-id (var-get next-dispensing-id))
      (participant (unwrap! (map-get? trial-participants { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (trial-id (get trial-id participant))
      (medication (unwrap! (map-get? trial-medication-inventory { trial-id: trial-id, medication-lot: medication-lot }) ERR-INSUFFICIENT-TRIAL-MEDICATION))
    )
    (asserts! (is-authorized-pharmacist) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get quantity medication) quantity-dispensed) ERR-INSUFFICIENT-TRIAL-MEDICATION)
    (asserts! (> quantity-dispensed u0) ERR-INVALID-INPUT)

    ;; Record dispensing
    (map-set trial-medication-dispensing
      { dispensing-id: dispensing-id }
      {
        participant-id: participant-id,
        visit-id: visit-id,
        medication-lot: medication-lot,
        quantity-dispensed: quantity-dispensed,
        dispensing-date: block-height,
        return-date: none,
        quantity-returned: none,
        compliance-rate: none,
        pharmacist-address: tx-sender,
        dispensing-notes: dispensing-notes
      }
    )

    ;; Update inventory
    (map-set trial-medication-inventory
      { trial-id: trial-id, medication-lot: medication-lot }
      (merge medication { quantity: (- (get quantity medication) quantity-dispensed) })
    )

    (var-set next-dispensing-id (+ dispensing-id u1))
    (ok dispensing-id)
  )
)

;; Adverse Event Reporting
(define-public (report-adverse-event
  (participant-id uint)
  (event-description (string-ascii 300))
  (severity uint)
  (onset-date uint)
  (serious bool)
  (related-to-study-drug bool)
  (action-taken (string-ascii 200))
)
  (let
    (
      (adverse-event-id (var-get next-adverse-event-id))
      (participant (unwrap! (map-get? trial-participants { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (trial-id (get trial-id participant))
    )
    (asserts! (is-trial-staff trial-id) ERR-NOT-AUTHORIZED)
    (asserts! (> (len event-description) u0) ERR-INVALID-INPUT)
    (asserts! (<= severity AE-SEVERITY-LIFE-THREATENING) ERR-INVALID-INPUT)

    (map-set adverse-events
      { adverse-event-id: adverse-event-id }
      {
        participant-id: participant-id,
        event-description: event-description,
        severity: severity,
        onset-date: onset-date,
        resolution-date: none,
        serious: serious,
        related-to-study-drug: related-to-study-drug,
        action-taken: action-taken,
        outcome: none,
        reporter-address: tx-sender,
        report-date: block-height
      }
    )

    (var-set next-adverse-event-id (+ adverse-event-id u1))
    (ok adverse-event-id)
  )
)

;; Read-Only Functions
(define-read-only (get-clinical-trial (trial-id uint))
  (map-get? clinical-trials { trial-id: trial-id })
)

(define-read-only (get-trial-by-protocol (protocol-number (string-ascii 50)))
  (match (map-get? trial-by-protocol { protocol-number: protocol-number })
    protocol-info (map-get? clinical-trials { trial-id: (get trial-id protocol-info) })
    none
  )
)

(define-read-only (get-trial-participant (participant-id uint))
  (map-get? trial-participants { participant-id: participant-id })
)

(define-read-only (get-participant-by-patient (patient-id uint) (trial-id uint))
  (match (map-get? participant-by-patient { patient-id: patient-id, trial-id: trial-id })
    participant-info (map-get? trial-participants { participant-id: (get participant-id participant-info) })
    none
  )
)

(define-read-only (get-trial-visit (visit-id uint))
  (map-get? trial-visits { visit-id: visit-id })
)

(define-read-only (get-trial-medication (trial-id uint) (medication-lot (string-ascii 50)))
  (map-get? trial-medication-inventory { trial-id: trial-id, medication-lot: medication-lot })
)

(define-read-only (get-medication-dispensing (dispensing-id uint))
  (map-get? trial-medication-dispensing { dispensing-id: dispensing-id })
)

(define-read-only (get-adverse-event (adverse-event-id uint))
  (map-get? adverse-events { adverse-event-id: adverse-event-id })
)

(define-read-only (get-next-trial-id)
  (var-get next-trial-id)
)

(define-read-only (get-next-participant-id)
  (var-get next-participant-id)
)

(define-read-only (get-next-visit-id)
  (var-get next-visit-id)
)

(define-read-only (get-next-adverse-event-id)
  (var-get next-adverse-event-id)
)

(define-read-only (get-next-dispensing-id)
  (var-get next-dispensing-id)
)
