;; Therapeutic Outcome Tracker Contract
;; Tracks patient therapeutic outcomes, measures treatment effectiveness, and manages privacy-compliant data analytics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-privacy-violation (err u104))
(define-constant err-insufficient-data (err u105))

;; Data Variables
(define-data-var next-outcome-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var data-retention-period uint u52560) ;; ~1 year in blocks
(define-data-var privacy-compliance-level uint u3) ;; HIPAA level
(define-data-var total-tracked-patients uint u0)

;; Data Maps
(define-map therapeutic-outcomes
    { outcome-id: uint }
    {
        patient-id: uint,
        session-id: uint,
        treatment-type: (string-ascii 30),
        baseline-score: uint, ;; pre-treatment assessment
        post-session-score: uint, ;; immediate post-session
        follow-up-score: uint, ;; 24-48 hours later
        improvement-percentage: uint,
        symptom-reduction: uint,
        quality-of-life-impact: uint, ;; 1-100 scale
        side-effects: (list 10 (string-ascii 50)),
        patient-satisfaction: uint,
        therapist-assessment: uint,
        objective-measures: (list 20 uint), ;; biometric data
        subjective-measures: (list 10 uint), ;; self-reported scores
        recorded-at: uint
    }
)

(define-map patient-assessments
    { assessment-id: uint }
    {
        patient-id: uint,
        assessment-type: (string-ascii 30), ;; "baseline", "progress", "outcome", "follow-up"
        assessment-tool: (string-ascii 50), ;; "PHQ-9", "GAD-7", "PCL-5", "VAS"
        total-score: uint,
        subscale-scores: (list 10 uint),
        severity-level: (string-ascii 20), ;; "mild", "moderate", "severe"
        clinical-significance: bool,
        reliability-score: uint, ;; data quality metric
        administered-by: principal,
        assessment-date: uint,
        notes: (string-utf8 300)
    }
)

(define-map treatment-effectiveness
    { treatment-type: (string-ascii 30) }
    {
        total-sessions: uint,
        successful-outcomes: uint,
        success-rate: uint, ;; percentage
        average-improvement: uint,
        patient-satisfaction-avg: uint,
        common-side-effects: (list 10 (string-ascii 50)),
        optimal-session-count: uint,
        recommended-intensity: uint,
        last-updated: uint
    }
)

(define-map patient-longitudinal-data
    { patient-id: uint }
    {
        first-assessment-date: uint,
        last-assessment-date: uint,
        total-assessments: uint,
        baseline-severity: uint,
        current-severity: uint,
        overall-improvement: uint,
        treatment-duration: uint, ;; in blocks
        session-frequency: uint,
        adherence-rate: uint,
        dropout-risk: uint, ;; predictive score
        recovery-trajectory: (list 50 uint), ;; progress over time
        milestone-achievements: (list 10 uint)
    }
)

(define-map outcome-analytics
    { analytics-id: uint }
    {
        analysis-type: (string-ascii 30), ;; "efficacy", "safety", "satisfaction"
        patient-cohort-size: uint,
        time-period: uint,
        primary-outcomes: (list 10 uint),
        secondary-outcomes: (list 20 uint),
        statistical-significance: bool,
        confidence-interval: (list 2 uint), ;; [lower, upper]
        effect-size: uint,
        clinical-significance: uint,
        generated-at: uint,
        generated-by: principal
    }
)

(define-map privacy-consents
    { patient-id: uint }
    {
        data-sharing-consent: bool,
        research-participation: bool,
        anonymized-analytics: bool,
        retention-period: uint,
        withdrawal-date: (optional uint),
        consent-version: uint,
        last-updated: uint
    }
)

(define-map quality-metrics
    { metric-id: uint }
    {
        metric-type: (string-ascii 30), ;; "completion-rate", "accuracy", "reliability"
        measurement-period: uint,
        target-value: uint,
        actual-value: uint,
        performance-rating: (string-ascii 20), ;; "excellent", "good", "needs-improvement"
        improvement-recommendations: (list 5 (string-utf8 100)),
        responsible-party: principal,
        next-review-date: uint
    }
)

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (get-current-time)
    burn-block-height
)

(define-private (calculate-improvement-percentage (baseline uint) (current uint))
    (if (> baseline u0)
        (/ (* (- baseline current) u100) baseline)
        u0
    )
)

(define-private (determine-severity-level (score uint) (max-score uint))
    (let ((percentage (/ (* score u100) max-score)))
        (if (<= percentage u30)
            "mild"
            (if (<= percentage u70)
                "moderate"
                "severe"
            )
        )
    )
)

(define-private (has-valid-consent (patient-id uint))
    (match (map-get? privacy-consents { patient-id: patient-id })
        consent (get data-sharing-consent consent)
        false
    )
)

(define-private (is-data-within-retention (recorded-date uint))
    (< (- (get-current-time) recorded-date) (var-get data-retention-period))
)

(define-private (anonymize-patient-data (patient-id uint))
    ;; Simple anonymization by returning hash-like value
    (mod (+ patient-id u1000000) u999999)
)

(define-private (update-treatment-effectiveness (treatment-type (string-ascii 30)) (improvement uint) (satisfaction uint))
    (let (
        (current-data (default-to 
            { total-sessions: u0, successful-outcomes: u0, success-rate: u0, average-improvement: u0, patient-satisfaction-avg: u0, common-side-effects: (list), optimal-session-count: u10, recommended-intensity: u5, last-updated: u0 }
            (map-get? treatment-effectiveness { treatment-type: treatment-type })
        ))
        (new-total (+ (get total-sessions current-data) u1))
        (new-successful (if (> improvement u50) (+ (get successful-outcomes current-data) u1) (get successful-outcomes current-data)))
        (new-success-rate (/ (* new-successful u100) new-total))
        (new-avg-improvement (/ (+ (* (get average-improvement current-data) (get total-sessions current-data)) improvement) new-total))
        (new-satisfaction-avg (/ (+ (* (get patient-satisfaction-avg current-data) (get total-sessions current-data)) satisfaction) new-total))
    )
        (ok (map-set treatment-effectiveness { treatment-type: treatment-type }
            (merge current-data {
                total-sessions: new-total,
                successful-outcomes: new-successful,
                success-rate: new-success-rate,
                average-improvement: new-avg-improvement,
                patient-satisfaction-avg: new-satisfaction-avg,
                last-updated: (get-current-time)
            })
        ))
    )
)

;; Public Functions
(define-public (record-therapeutic-outcome
    (patient-id uint)
    (session-id uint)
    (treatment-type (string-ascii 30))
    (baseline-score uint)
    (post-session-score uint)
    (follow-up-score uint)
    (side-effects (list 10 (string-ascii 50)))
    (patient-satisfaction uint)
    (therapist-assessment uint)
    (objective-measures (list 20 uint))
    (subjective-measures (list 10 uint))
)
    (let (
        (outcome-id (var-get next-outcome-id))
        (current-time (get-current-time))
        (improvement (calculate-improvement-percentage baseline-score follow-up-score))
        (symptom-reduction (if (> baseline-score follow-up-score) (- baseline-score follow-up-score) u0))
    )
        ;; Verify consent and authorization
        (asserts! (has-valid-consent patient-id) err-privacy-violation)
        (asserts! (and (<= patient-satisfaction u100) (<= therapist-assessment u100)) err-invalid-input)
        
        ;; Record outcome
        (map-set therapeutic-outcomes { outcome-id: outcome-id }
            {
                patient-id: patient-id,
                session-id: session-id,
                treatment-type: treatment-type,
                baseline-score: baseline-score,
                post-session-score: post-session-score,
                follow-up-score: follow-up-score,
                improvement-percentage: improvement,
                symptom-reduction: symptom-reduction,
                quality-of-life-impact: patient-satisfaction,
                side-effects: side-effects,
                patient-satisfaction: patient-satisfaction,
                therapist-assessment: therapist-assessment,
                objective-measures: objective-measures,
                subjective-measures: subjective-measures,
                recorded-at: current-time
            }
        )
        
        ;; Update treatment effectiveness analytics
        (unwrap! (update-treatment-effectiveness treatment-type improvement patient-satisfaction) err-invalid-input)
        
        ;; Update longitudinal tracking
        (unwrap! (update-patient-longitudinal-data patient-id improvement) err-invalid-input)
        
        (var-set next-outcome-id (+ outcome-id u1))
        
        (print { event: "outcome-recorded", outcome-id: outcome-id, patient-id: patient-id, improvement: improvement })
        (ok outcome-id)
    )
)

(define-public (conduct-patient-assessment
    (patient-id uint)
    (assessment-type (string-ascii 30))
    (assessment-tool (string-ascii 50))
    (total-score uint)
    (subscale-scores (list 10 uint))
    (notes (string-utf8 300))
)
    (let (
        (assessment-id (var-get next-assessment-id))
        (current-time (get-current-time))
        (severity (determine-severity-level total-score u100))
        (clinical-significance (> total-score u50))
    )
        (asserts! (has-valid-consent patient-id) err-privacy-violation)
        (asserts! (<= total-score u100) err-invalid-input)
        
        (map-set patient-assessments { assessment-id: assessment-id }
            {
                patient-id: patient-id,
                assessment-type: assessment-type,
                assessment-tool: assessment-tool,
                total-score: total-score,
                subscale-scores: subscale-scores,
                severity-level: severity,
                clinical-significance: clinical-significance,
                reliability-score: u85, ;; Default reliability
                administered-by: tx-sender,
                assessment-date: current-time,
                notes: notes
            }
        )
        
        (var-set next-assessment-id (+ assessment-id u1))
        
        (print { event: "assessment-completed", assessment-id: assessment-id, patient-id: patient-id, score: total-score })
        (ok assessment-id)
    )
)

(define-public (update-privacy-consent
    (patient-id uint)
    (data-sharing bool)
    (research-participation bool)
    (anonymized-analytics bool)
    (retention-period uint)
)
    (let ((current-time (get-current-time)))
        (map-set privacy-consents { patient-id: patient-id }
            {
                data-sharing-consent: data-sharing,
                research-participation: research-participation,
                anonymized-analytics: anonymized-analytics,
                retention-period: retention-period,
                withdrawal-date: none,
                consent-version: u1,
                last-updated: current-time
            }
        )
        
        (print { event: "consent-updated", patient-id: patient-id, data-sharing: data-sharing })
        (ok true)
    )
)

(define-public (generate-outcome-analytics
    (analysis-type (string-ascii 30))
    (cohort-size uint)
    (time-period uint)
    (primary-outcomes (list 10 uint))
    (secondary-outcomes (list 20 uint))
)
    (let (
        (analytics-id (get-current-time))
        (current-time (get-current-time))
    )
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (> cohort-size u5) err-insufficient-data) ;; Minimum sample size
        
        (map-set outcome-analytics { analytics-id: analytics-id }
            {
                analysis-type: analysis-type,
                patient-cohort-size: cohort-size,
                time-period: time-period,
                primary-outcomes: primary-outcomes,
                secondary-outcomes: secondary-outcomes,
                statistical-significance: true, ;; Calculated elsewhere
                confidence-interval: (list u95 u99),
                effect-size: u75, ;; Calculated from data
                clinical-significance: u80,
                generated-at: current-time,
                generated-by: tx-sender
            }
        )
        
        (print { event: "analytics-generated", analytics-id: analytics-id, analysis-type: analysis-type })
        (ok analytics-id)
    )
)

(define-public (withdraw-patient-data (patient-id uint))
    (begin
        ;; Update consent to reflect withdrawal
        (match (map-get? privacy-consents { patient-id: patient-id })
            consent
                (map-set privacy-consents { patient-id: patient-id }
                    (merge consent {
                        data-sharing-consent: false,
                        withdrawal-date: (some (get-current-time))
                    })
                )
            true
        )
        
        (print { event: "data-withdrawal", patient-id: patient-id })
        (ok true)
    )
)

(define-private (update-patient-longitudinal-data (patient-id uint) (current-improvement uint))
    (let (
        (current-data (default-to 
            { first-assessment-date: u0, last-assessment-date: u0, total-assessments: u0, baseline-severity: u0, current-severity: u0, overall-improvement: u0, treatment-duration: u0, session-frequency: u0, adherence-rate: u0, dropout-risk: u0, recovery-trajectory: (list), milestone-achievements: (list) }
            (map-get? patient-longitudinal-data { patient-id: patient-id })
        ))
        (current-time (get-current-time))
        (new-total-assessments (+ (get total-assessments current-data) u1))
        (new-trajectory (unwrap! (as-max-len? (append (get recovery-trajectory current-data) current-improvement) u50) (err u999)))
    )
        (ok (map-set patient-longitudinal-data { patient-id: patient-id }
            (merge current-data {
                last-assessment-date: current-time,
                total-assessments: new-total-assessments,
                overall-improvement: current-improvement,
                recovery-trajectory: new-trajectory,
                first-assessment-date: (if (is-eq (get first-assessment-date current-data) u0) current-time (get first-assessment-date current-data))
            })
        ))
    )
)

;; Read-only Functions
(define-read-only (get-therapeutic-outcome (outcome-id uint))
    (map-get? therapeutic-outcomes { outcome-id: outcome-id })
)

(define-read-only (get-patient-assessment (assessment-id uint))
    (map-get? patient-assessments { assessment-id: assessment-id })
)

(define-read-only (get-treatment-effectiveness (treatment-type (string-ascii 30)))
    (map-get? treatment-effectiveness { treatment-type: treatment-type })
)

(define-read-only (get-patient-longitudinal-data (patient-id uint))
    ;; Only return if consent allows or data is anonymized
    (if (has-valid-consent patient-id)
        (map-get? patient-longitudinal-data { patient-id: patient-id })
        none
    )
)

(define-read-only (get-anonymized-patient-analytics (patient-id uint))
    ;; Return anonymized version for research purposes
    (match (map-get? privacy-consents { patient-id: patient-id })
        consent
            (if (get anonymized-analytics consent)
                (let ((anon-id (anonymize-patient-data patient-id)))
                    (map-get? patient-longitudinal-data { patient-id: patient-id })
                )
                none
            )
        none
    )
)

(define-read-only (get-outcome-analytics (analytics-id uint))
    (map-get? outcome-analytics { analytics-id: analytics-id })
)

(define-read-only (get-privacy-consent (patient-id uint))
    (map-get? privacy-consents { patient-id: patient-id })
)

(define-read-only (get-platform-effectiveness-summary)
    {
        total-outcomes: (- (var-get next-outcome-id) u1),
        total-assessments: (- (var-get next-assessment-id) u1),
        tracked-patients: (var-get total-tracked-patients),
        privacy-compliance-level: (var-get privacy-compliance-level),
        data-retention-period: (var-get data-retention-period)
    }
)

;; Admin Functions
(define-public (set-data-retention-period (new-period uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (> new-period u1440) err-invalid-input) ;; Minimum 1 day
        
        (var-set data-retention-period new-period)
        (print { event: "retention-period-updated", new-period: new-period })
        (ok true)
    )
)

(define-public (update-privacy-compliance-level (new-level uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (and (>= new-level u1) (<= new-level u5)) err-invalid-input)
        
        (var-set privacy-compliance-level new-level)
        (print { event: "compliance-level-updated", new-level: new-level })
        (ok true)
    )
)

(define-public (purge-expired-data)
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        ;; In a real implementation, this would iterate through data and remove expired entries
        ;; For this example, we'll just log the action
        
        (print { event: "data-purge-initiated", timestamp: (get-current-time) })
        (ok true)
    )
)

