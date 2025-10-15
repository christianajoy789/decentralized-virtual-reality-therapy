;; VR Therapy Coordinator Contract
;; Coordinates VR therapy sessions between patients and therapists with immersive treatment protocols

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-session-active (err u104))
(define-constant err-therapist-not-certified (err u105))
(define-constant err-insufficient-funds (err u106))

;; Data Variables
(define-data-var next-session-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-therapist-id uint u1)
(define-data-var platform-fee uint u50000) ;; 0.05 STX
(define-data-var emergency-protocol-active bool false)

;; Data Maps
(define-map therapy-sessions
    { session-id: uint }
    {
        patient-id: uint,
        therapist-id: uint,
        treatment-type: (string-ascii 30), ;; "ptsd", "phobia", "anxiety", "pain-management"
        vr-environment: (string-ascii 50), ;; "battlefield", "heights", "social", "nature"
        session-duration: uint, ;; in blocks
        scheduled-time: uint,
        actual-start-time: uint,
        actual-end-time: uint,
        status: (string-ascii 20), ;; "scheduled", "active", "completed", "cancelled", "emergency"
        intensity-level: uint, ;; 1-10 scale
        biometric-monitoring: bool,
        emergency-stop-enabled: bool,
        session-notes: (string-utf8 500),
        created-at: uint
    }
)

(define-map patients
    { patient-id: uint }
    {
        patient-address: principal,
        age: uint,
        primary-condition: (string-ascii 30),
        severity-score: uint, ;; 1-100 scale
        treatment-history: (list 20 uint), ;; session IDs
        emergency-contact: (string-utf8 100),
        consent-forms: (list 5 (string-ascii 50)),
        insurance-verified: bool,
        active-treatment: bool,
        registered-at: uint
    }
)

(define-map therapists
    { therapist-id: uint }
    {
        therapist-address: principal,
        license-number: (string-ascii 50),
        specializations: (list 10 (string-ascii 30)),
        certification-level: uint, ;; 1-5 scale
        years-experience: uint,
        vr-training-completed: bool,
        active-patients: (list 50 uint),
        session-count: uint,
        average-rating: uint, ;; 1-100 scale
        verified-at: uint
    }
)

(define-map treatment-protocols
    { protocol-id: uint }
    {
        protocol-name: (string-utf8 100),
        condition-type: (string-ascii 30),
        vr-environments: (list 10 (string-ascii 50)),
        session-sequence: (list 20 uint), ;; ordered session types
        duration-per-session: uint,
        intensity-progression: (list 10 uint),
        safety-parameters: (list 5 uint),
        efficacy-rate: uint, ;; percentage
        created-by: uint ;; therapist-id
    }
)

(define-map session-monitoring
    { session-id: uint }
    {
        heart-rate-data: (list 100 uint),
        stress-levels: (list 100 uint),
        comfort-ratings: (list 20 uint),
        interaction-metrics: (list 50 uint),
        safety-alerts: (list 10 (string-ascii 50)),
        emergency-triggers: uint,
        therapist-interventions: uint,
        session-effectiveness: uint
    }
)

(define-map patient-progress
    { patient-id: uint }
    {
        total-sessions: uint,
        completed-sessions: uint,
        progress-score: uint, ;; 1-100 scale
        symptom-improvement: uint, ;; percentage
        treatment-adherence: uint, ;; percentage
        last-session-date: uint,
        next-recommended-session: uint,
        treatment-plan-id: uint
    }
)

(define-map emergency-protocols
    { protocol-id: uint }
    {
        trigger-conditions: (list 10 (string-ascii 30)),
        response-actions: (list 10 (string-ascii 50)),
        escalation-steps: (list 5 (string-ascii 100)),
        contact-emergency-services: bool,
        auto-terminate-session: bool,
        notification-recipients: (list 5 principal)
    }
)

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (get-current-time)
    burn-block-height
)

(define-private (is-valid-therapist (therapist-id uint))
    (match (map-get? therapists { therapist-id: therapist-id })
        therapist (get vr-training-completed therapist)
        false
    )
)

(define-private (is-patient-eligible (patient-id uint))
    (match (map-get? patients { patient-id: patient-id })
        patient (get active-treatment patient)
        false
    )
)

(define-private (calculate-session-fee (duration uint) (intensity uint))
    (+ (var-get platform-fee) (* duration intensity))
)

(define-private (add-session-to-patient (patient-id uint) (session-id uint))
    (match (map-get? patients { patient-id: patient-id })
        patient
            (let ((current-history (get treatment-history patient)))
                (ok (map-set patients { patient-id: patient-id }
                    (merge patient {
                        treatment-history: (unwrap! (as-max-len? (append current-history session-id) u20) (err u999))
                    })
                ))
            )
        err-not-found
    )
)

(define-private (check-emergency-conditions (session-id uint) (heart-rate uint) (stress-level uint))
    (if (or (> heart-rate u150) (> stress-level u90))
        (begin
            (try! (emergency-stop-session session-id))
            (var-set emergency-protocol-active true)
            (ok true)
        )
        (ok false)
    )
)

;; Public Functions
(define-public (register-patient
    (age uint)
    (primary-condition (string-ascii 30))
    (severity-score uint)
    (emergency-contact (string-utf8 100))
    (consent-forms (list 5 (string-ascii 50)))
)
    (let (
        (patient-id (var-get next-patient-id))
        (current-time (get-current-time))
    )
        (asserts! (and (>= age u18) (<= age u100)) err-invalid-input)
        (asserts! (and (>= severity-score u1) (<= severity-score u100)) err-invalid-input)
        
        (map-set patients { patient-id: patient-id }
            {
                patient-address: tx-sender,
                age: age,
                primary-condition: primary-condition,
                severity-score: severity-score,
                treatment-history: (list),
                emergency-contact: emergency-contact,
                consent-forms: consent-forms,
                insurance-verified: false,
                active-treatment: true,
                registered-at: current-time
            }
        )
        
        (var-set next-patient-id (+ patient-id u1))
        
        (print { event: "patient-registered", patient-id: patient-id, condition: primary-condition })
        (ok patient-id)
    )
)

(define-public (register-therapist
    (license-number (string-ascii 50))
    (specializations (list 10 (string-ascii 30)))
    (certification-level uint)
    (years-experience uint)
)
    (let (
        (therapist-id (var-get next-therapist-id))
        (current-time (get-current-time))
    )
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (and (>= certification-level u1) (<= certification-level u5)) err-invalid-input)
        
        (map-set therapists { therapist-id: therapist-id }
            {
                therapist-address: tx-sender,
                license-number: license-number,
                specializations: specializations,
                certification-level: certification-level,
                years-experience: years-experience,
                vr-training-completed: false,
                active-patients: (list),
                session-count: u0,
                average-rating: u50,
                verified-at: current-time
            }
        )
        
        (var-set next-therapist-id (+ therapist-id u1))
        
        (print { event: "therapist-registered", therapist-id: therapist-id, license: license-number })
        (ok therapist-id)
    )
)

(define-public (schedule-therapy-session
    (patient-id uint)
    (therapist-id uint)
    (treatment-type (string-ascii 30))
    (vr-environment (string-ascii 50))
    (session-duration uint)
    (scheduled-time uint)
    (intensity-level uint)
)
    (let (
        (session-id (var-get next-session-id))
        (current-time (get-current-time))
        (session-fee (calculate-session-fee session-duration intensity-level))
    )
        (asserts! (is-patient-eligible patient-id) err-not-found)
        (asserts! (is-valid-therapist therapist-id) err-therapist-not-certified)
        (asserts! (and (>= intensity-level u1) (<= intensity-level u10)) err-invalid-input)
        (asserts! (> scheduled-time current-time) err-invalid-input)
        
        ;; Process session fee payment
        (try! (stx-transfer? session-fee tx-sender contract-owner))
        
        ;; Create session
        (map-set therapy-sessions { session-id: session-id }
            {
                patient-id: patient-id,
                therapist-id: therapist-id,
                treatment-type: treatment-type,
                vr-environment: vr-environment,
                session-duration: session-duration,
                scheduled-time: scheduled-time,
                actual-start-time: u0,
                actual-end-time: u0,
                status: "scheduled",
                intensity-level: intensity-level,
                biometric-monitoring: true,
                emergency-stop-enabled: true,
                session-notes: u"",
                created-at: current-time
            }
        )
        
        ;; Update patient treatment history
        (try! (add-session-to-patient patient-id session-id))
        
        (var-set next-session-id (+ session-id u1))
        
        (print { event: "session-scheduled", session-id: session-id, patient-id: patient-id, therapist-id: therapist-id })
        (ok session-id)
    )
)

(define-public (start-therapy-session (session-id uint))
    (let (
        (session (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
        (current-time (get-current-time))
    )
        (asserts! (is-eq (get status session) "scheduled") err-invalid-input)
        (asserts! (>= current-time (get scheduled-time session)) err-invalid-input)
        
        ;; Check if caller is the assigned therapist
        (let ((therapist (unwrap! (map-get? therapists { therapist-id: (get therapist-id session) }) err-not-found)))
            (asserts! (is-eq tx-sender (get therapist-address therapist)) err-unauthorized)
        )
        
        (map-set therapy-sessions { session-id: session-id }
            (merge session {
                status: "active",
                actual-start-time: current-time
            })
        )
        
        ;; Initialize session monitoring
        (map-set session-monitoring { session-id: session-id }
            {
                heart-rate-data: (list),
                stress-levels: (list),
                comfort-ratings: (list),
                interaction-metrics: (list),
                safety-alerts: (list),
                emergency-triggers: u0,
                therapist-interventions: u0,
                session-effectiveness: u50
            }
        )
        
        (print { event: "session-started", session-id: session-id, start-time: current-time })
        (ok true)
    )
)

(define-public (update-biometric-data (session-id uint) (heart-rate uint) (stress-level uint))
    (let (
        (session (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
        (monitoring (unwrap! (map-get? session-monitoring { session-id: session-id }) err-not-found))
    )
        (asserts! (is-eq (get status session) "active") err-invalid-input)
        
        ;; Update monitoring data
        (map-set session-monitoring { session-id: session-id }
            (merge monitoring {
                heart-rate-data: (unwrap! (as-max-len? (append (get heart-rate-data monitoring) heart-rate) u100) (err u999)),
                stress-levels: (unwrap! (as-max-len? (append (get stress-levels monitoring) stress-level) u100) (err u999))
            })
        )
        
        ;; Check for emergency conditions
        (try! (check-emergency-conditions session-id heart-rate stress-level))
        
        (print { event: "biometrics-updated", session-id: session-id, heart-rate: heart-rate, stress: stress-level })
        (ok true)
    )
)

(define-public (complete-therapy-session (session-id uint) (session-notes (string-utf8 500)) (effectiveness-rating uint))
    (let (
        (session (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
        (current-time (get-current-time))
    )
        (asserts! (is-eq (get status session) "active") err-invalid-input)
        (asserts! (<= effectiveness-rating u100) err-invalid-input)
        
        ;; Check if caller is the assigned therapist
        (let ((therapist (unwrap! (map-get? therapists { therapist-id: (get therapist-id session) }) err-not-found)))
            (asserts! (is-eq tx-sender (get therapist-address therapist)) err-unauthorized)
        )
        
        (map-set therapy-sessions { session-id: session-id }
            (merge session {
                status: "completed",
                actual-end-time: current-time,
                session-notes: session-notes
            })
        )
        
        ;; Update session monitoring with final effectiveness
        (match (map-get? session-monitoring { session-id: session-id })
            monitoring
                (map-set session-monitoring { session-id: session-id }
                    (merge monitoring { session-effectiveness: effectiveness-rating })
                )
            true
        )
        
        ;; Update patient progress
        (unwrap! (update-patient-progress (get patient-id session) effectiveness-rating) err-invalid-input)
        
        (print { event: "session-completed", session-id: session-id, effectiveness: effectiveness-rating })
        (ok true)
    )
)

(define-public (emergency-stop-session (session-id uint))
    (let (
        (session (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
        (current-time (get-current-time))
    )
        (asserts! (is-eq (get status session) "active") err-invalid-input)
        
        (map-set therapy-sessions { session-id: session-id }
            (merge session {
                status: "emergency",
                actual-end-time: current-time
            })
        )
        
        ;; Increment emergency triggers counter
        (match (map-get? session-monitoring { session-id: session-id })
            monitoring
                (map-set session-monitoring { session-id: session-id }
                    (merge monitoring {
                        emergency-triggers: (+ (get emergency-triggers monitoring) u1)
                    })
                )
            true
        )
        
        (print { event: "emergency-stop", session-id: session-id, time: current-time })
        (ok true)
    )
)

(define-private (update-patient-progress (patient-id uint) (session-effectiveness uint))
    (let (
        (current-progress (default-to 
            { total-sessions: u0, completed-sessions: u0, progress-score: u0, symptom-improvement: u0, treatment-adherence: u0, last-session-date: u0, next-recommended-session: u0, treatment-plan-id: u0 }
            (map-get? patient-progress { patient-id: patient-id })
        ))
        (new-total (+ (get total-sessions current-progress) u1))
        (new-completed (+ (get completed-sessions current-progress) u1))
        (new-progress-score (/ (+ (* (get progress-score current-progress) (get total-sessions current-progress)) session-effectiveness) new-total))
    )
        (map-set patient-progress { patient-id: patient-id }
            (merge current-progress {
                total-sessions: new-total,
                completed-sessions: new-completed,
                progress-score: new-progress-score,
                last-session-date: (get-current-time),
                next-recommended-session: (+ (get-current-time) u1008) ;; 1 week
            })
        )
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-session-info (session-id uint))
    (map-get? therapy-sessions { session-id: session-id })
)

(define-read-only (get-patient-info (patient-id uint))
    (map-get? patients { patient-id: patient-id })
)

(define-read-only (get-therapist-info (therapist-id uint))
    (map-get? therapists { therapist-id: therapist-id })
)

(define-read-only (get-session-monitoring (session-id uint))
    (map-get? session-monitoring { session-id: session-id })
)

(define-read-only (get-patient-progress (patient-id uint))
    (map-get? patient-progress { patient-id: patient-id })
)

(define-read-only (get-platform-stats)
    {
        total-sessions: (- (var-get next-session-id) u1),
        total-patients: (- (var-get next-patient-id) u1),
        total-therapists: (- (var-get next-therapist-id) u1),
        platform-fee: (var-get platform-fee),
        emergency-active: (var-get emergency-protocol-active)
    }
)

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (var-set platform-fee new-fee)
        (print { event: "platform-fee-updated", new-fee: new-fee })
        (ok true)
    )
)

(define-public (verify-therapist-vr-training (therapist-id uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        
        (match (map-get? therapists { therapist-id: therapist-id })
            therapist
                (begin
                    (map-set therapists { therapist-id: therapist-id }
                        (merge therapist { vr-training-completed: true })
                    )
                    (print { event: "therapist-vr-certified", therapist-id: therapist-id })
                    (ok true)
                )
            err-not-found
        )
    )
)

(define-public (deactivate-emergency-protocol)
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (var-set emergency-protocol-active false)
        (print { event: "emergency-protocol-deactivated" })
        (ok true)
    )
)

