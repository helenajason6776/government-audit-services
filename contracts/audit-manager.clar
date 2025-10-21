;; Government Audit Services Smart Contract

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-AUDIT-NOT-FOUND (err u102))
(define-constant ERR-FINDING-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-audit-id uint u1)
(define-data-var next-finding-id uint u1)

;; Audit status constants
(define-constant STATUS-PLANNING "planning")
(define-constant STATUS-FIELDWORK "fieldwork")
(define-constant STATUS-REPORTING "reporting")
(define-constant STATUS-COMPLETED "completed")

;; Data structures
(define-map audits
    { audit-id: uint }
    {
        client-agency: (string-ascii 200),
        audit-type: (string-ascii 100),
        lead-auditor: principal,
        audit-scope: (string-ascii 500),
        start-date: uint,
        planned-end-date: uint,
        actual-end-date: (optional uint),
        status: (string-ascii 20),
        budget: uint,
        is-completed: bool
    }
)

(define-map audit-planning
    { audit-id: uint }
    {
        risk-assessment-completed: bool,
        materiality-determined: bool,
        sampling-plan-developed: bool,
        team-assigned: bool,
        planning-notes: (string-ascii 500)
    }
)

(define-map fieldwork-activities
    { audit-id: uint, activity-type: (string-ascii 50) }
    {
        activity-description: (string-ascii 300),
        assigned-auditor: principal,
        scheduled-date: uint,
        completion-date: (optional uint),
        hours-spent: uint,
        is-completed: bool,
        notes: (string-ascii 400)
    }
)

(define-map audit-findings
    { finding-id: uint }
    {
        audit-id: uint,
        finding-title: (string-ascii 200),
        condition: (string-ascii 500),
        criteria: (string-ascii 300),
        cause: (string-ascii 300),
        effect: (string-ascii 300),
        recommendation: (string-ascii 500),
        severity: (string-ascii 20),
        identified-by: principal,
        identification-date: uint
    }
)

(define-map audit-reports
    { audit-id: uint }
    {
        report-title: (string-ascii 200),
        executive-summary: (string-ascii 1000),
        total-findings: uint,
        report-hash: (string-ascii 100),
        draft-completion-date: uint,
        final-issue-date: (optional uint),
        is-final: bool
    }
)

(define-map audit-team-members
    { audit-id: uint, auditor: principal }
    {
        role: (string-ascii 50),
        assignment-date: uint,
        hourly-rate: uint,
        is-active: bool
    }
)

;; Public functions

;; Create new audit engagement
(define-public (create-audit (client-agency (string-ascii 200)) (audit-type (string-ascii 100))
                            (audit-scope (string-ascii 500)) (planned-end-date uint) (budget uint))
    (let ((audit-id (var-get next-audit-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set audits
                { audit-id: audit-id }
                {
                    client-agency: client-agency,
                    audit-type: audit-type,
                    lead-auditor: tx-sender,
                    audit-scope: audit-scope,
                    start-date: stacks-block-height,
                    planned-end-date: planned-end-date,
                    actual-end-date: none,
                    status: STATUS-PLANNING,
                    budget: budget,
                    is-completed: false
                }
            )
            (var-set next-audit-id (+ audit-id u1))
            (ok audit-id)
        )
    )
)

;; Complete audit planning phase
(define-public (complete-planning (audit-id uint) (risk-assessment bool) (materiality bool)
                                 (sampling-plan bool) (team-assigned bool) (planning-notes (string-ascii 500)))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get lead-auditor audit-data)) ERR-NOT-AUTHORIZED)
            (map-set audit-planning
                { audit-id: audit-id }
                {
                    risk-assessment-completed: risk-assessment,
                    materiality-determined: materiality,
                    sampling-plan-developed: sampling-plan,
                    team-assigned: team-assigned,
                    planning-notes: planning-notes
                }
            )
            (map-set audits
                { audit-id: audit-id }
                (merge audit-data { status: STATUS-FIELDWORK })
            )
            (ok true)
        )
    )
)

;; Add fieldwork activity
(define-public (add-fieldwork-activity (audit-id uint) (activity-type (string-ascii 50))
                                      (activity-description (string-ascii 300)) (assigned-auditor principal)
                                      (scheduled-date uint))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get lead-auditor audit-data)) ERR-NOT-AUTHORIZED)
            (map-set fieldwork-activities
                { audit-id: audit-id, activity-type: activity-type }
                {
                    activity-description: activity-description,
                    assigned-auditor: assigned-auditor,
                    scheduled-date: scheduled-date,
                    completion-date: none,
                    hours-spent: u0,
                    is-completed: false,
                    notes: ""
                }
            )
            (ok true)
        )
    )
)

;; Complete fieldwork activity
(define-public (complete-fieldwork-activity (audit-id uint) (activity-type (string-ascii 50))
                                           (hours-spent uint) (notes (string-ascii 400)))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
          (activity-data (unwrap! (map-get? fieldwork-activities { audit-id: audit-id, activity-type: activity-type }) ERR-FINDING-NOT-FOUND)))
        (begin
            (asserts! (or (is-eq tx-sender (get assigned-auditor activity-data))
                         (is-eq tx-sender (get lead-auditor audit-data))) ERR-NOT-AUTHORIZED)
            (map-set fieldwork-activities
                { audit-id: audit-id, activity-type: activity-type }
                (merge activity-data {
                    completion-date: (some stacks-block-height),
                    hours-spent: hours-spent,
                    is-completed: true,
                    notes: notes
                })
            )
            (ok true)
        )
    )
)

;; Document audit finding
(define-public (document-finding (audit-id uint) (finding-title (string-ascii 200))
                                (condition (string-ascii 500)) (criteria (string-ascii 300))
                                (cause (string-ascii 300)) (effect (string-ascii 300))
                                (recommendation (string-ascii 500)) (severity (string-ascii 20)))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
          (finding-id (var-get next-finding-id)))
        (begin
            (asserts! (or (is-eq tx-sender (get lead-auditor audit-data))
                         (is-some (map-get? audit-team-members { audit-id: audit-id, auditor: tx-sender }))) ERR-NOT-AUTHORIZED)
            (map-set audit-findings
                { finding-id: finding-id }
                {
                    audit-id: audit-id,
                    finding-title: finding-title,
                    condition: condition,
                    criteria: criteria,
                    cause: cause,
                    effect: effect,
                    recommendation: recommendation,
                    severity: severity,
                    identified-by: tx-sender,
                    identification-date: stacks-block-height
                }
            )
            (var-set next-finding-id (+ finding-id u1))
            (ok finding-id)
        )
    )
)

;; Generate audit report
(define-public (generate-report (audit-id uint) (report-title (string-ascii 200))
                               (executive-summary (string-ascii 1000)) (total-findings uint)
                               (report-hash (string-ascii 100)))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get lead-auditor audit-data)) ERR-NOT-AUTHORIZED)
            (map-set audit-reports
                { audit-id: audit-id }
                {
                    report-title: report-title,
                    executive-summary: executive-summary,
                    total-findings: total-findings,
                    report-hash: report-hash,
                    draft-completion-date: stacks-block-height,
                    final-issue-date: none,
                    is-final: false
                }
            )
            (map-set audits
                { audit-id: audit-id }
                (merge audit-data { status: STATUS-REPORTING })
            )
            (ok true)
        )
    )
)

;; Assign team member to audit
(define-public (assign-team-member (audit-id uint) (auditor principal) (role (string-ascii 50))
                                  (hourly-rate uint))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get lead-auditor audit-data)) ERR-NOT-AUTHORIZED)
            (map-set audit-team-members
                { audit-id: audit-id, auditor: auditor }
                {
                    role: role,
                    assignment-date: stacks-block-height,
                    hourly-rate: hourly-rate,
                    is-active: true
                }
            )
            (ok true)
        )
    )
)

;; Finalize audit
(define-public (finalize-audit (audit-id uint))
    (let ((audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
          (report-data (unwrap! (map-get? audit-reports { audit-id: audit-id }) ERR-FINDING-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get lead-auditor audit-data)) ERR-NOT-AUTHORIZED)
            (map-set audits
                { audit-id: audit-id }
                (merge audit-data {
                    status: STATUS-COMPLETED,
                    actual-end-date: (some stacks-block-height),
                    is-completed: true
                })
            )
            (map-set audit-reports
                { audit-id: audit-id }
                (merge report-data {
                    final-issue-date: (some stacks-block-height),
                    is-final: true
                })
            )
            (ok true)
        )
    )
)

;; Read-only functions

;; Get audit details
(define-read-only (get-audit (audit-id uint))
    (map-get? audits { audit-id: audit-id })
)

;; Get audit planning details
(define-read-only (get-audit-planning (audit-id uint))
    (map-get? audit-planning { audit-id: audit-id })
)

;; Get fieldwork activity
(define-read-only (get-fieldwork-activity (audit-id uint) (activity-type (string-ascii 50)))
    (map-get? fieldwork-activities { audit-id: audit-id, activity-type: activity-type })
)

;; Get audit finding
(define-read-only (get-finding (finding-id uint))
    (map-get? audit-findings { finding-id: finding-id })
)

;; Get audit report
(define-read-only (get-audit-report (audit-id uint))
    (map-get? audit-reports { audit-id: audit-id })
)

;; Get team member details
(define-read-only (get-team-member (audit-id uint) (auditor principal))
    (map-get? audit-team-members { audit-id: audit-id, auditor: auditor })
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)


;; title: audit-manager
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

