;; audit-coordinator
;; Connects homeowners with auditors, generates reports, and manages improvements

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u900))
(define-constant err-not-found (err u901))
(define-constant err-unauthorized (err u902))
(define-constant err-invalid-data (err u903))

(define-data-var auditor-nonce uint u0)
(define-data-var audit-nonce uint u0)
(define-data-var improvement-nonce uint u0)
(define-data-var rebate-nonce uint u0)

(define-map auditors
    { auditor-id: uint }
    { auditor: principal, name: (string-ascii 100), certification: (string-ascii 100), rating: uint, audits-completed: uint, verified: bool }
)

(define-map audits
    { audit-id: uint }
    { homeowner: principal, auditor-id: uint, property-address: (string-ascii 200), audit-date: uint, completed: bool, report-hash: (optional (string-ascii 64)) }
)

(define-map improvements
    { improvement-id: uint }
    { audit-id: uint, improvement-type: (string-ascii 100), estimated-cost: uint, estimated-savings: uint, payback-period: uint, priority: uint }
)

(define-map rebates
    { rebate-id: uint }
    { improvement-id: uint, rebate-program: (string-ascii 100), rebate-amount: uint, eligibility-req: (string-ascii 300), applied: bool }
)

(define-map financing-options
    { audit-id: uint, option-id: uint }
    { financing-type: (string-ascii 100), provider: (string-ascii 100), terms: (string-ascii 300), interest-rate: uint }
)

(define-read-only (get-auditor (auditor-id uint))
    (map-get? auditors { auditor-id: auditor-id })
)

(define-read-only (get-audit (audit-id uint))
    (map-get? audits { audit-id: audit-id })
)

(define-read-only (get-improvement (improvement-id uint))
    (map-get? improvements { improvement-id: improvement-id })
)

(define-public (register-auditor (name (string-ascii 100)) (certification (string-ascii 100)))
    (let ((auditor-id (var-get auditor-nonce)))
        (map-set auditors { auditor-id: auditor-id }
            { auditor: tx-sender, name: name, certification: certification, rating: u0, audits-completed: u0, verified: false })
        (var-set auditor-nonce (+ auditor-id u1))
        (ok auditor-id)
    )
)

(define-public (verify-auditor (auditor-id uint))
    (let ((auditor (unwrap! (get-auditor auditor-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set auditors { auditor-id: auditor-id } (merge auditor { verified: true }))
        (ok true)
    )
)

(define-public (schedule-audit (auditor-id uint) (property-address (string-ascii 200)))
    (let ((audit-id (var-get audit-nonce)) (auditor (unwrap! (get-auditor auditor-id) err-not-found)))
        (asserts! (get verified auditor) err-unauthorized)
        (map-set audits { audit-id: audit-id }
            { homeowner: tx-sender, auditor-id: auditor-id, property-address: property-address, audit-date: stacks-block-height, completed: false, report-hash: none })
        (var-set audit-nonce (+ audit-id u1))
        (ok audit-id)
    )
)

(define-public (complete-audit (audit-id uint) (report-hash (string-ascii 64)))
    (let ((audit (unwrap! (get-audit audit-id) err-not-found)) (auditor (unwrap! (get-auditor (get auditor-id audit)) err-not-found)))
        (asserts! (is-eq tx-sender (get auditor auditor)) err-unauthorized)
        (map-set audits { audit-id: audit-id } (merge audit { completed: true, report-hash: (some report-hash) }))
        (map-set auditors { auditor-id: (get auditor-id audit) }
            (merge auditor { audits-completed: (+ (get audits-completed auditor) u1) }))
        (ok true)
    )
)

(define-public (add-improvement (audit-id uint) (improvement-type (string-ascii 100)) (estimated-cost uint) (estimated-savings uint) (payback-period uint) (priority uint))
    (let ((improvement-id (var-get improvement-nonce)) (audit (unwrap! (get-audit audit-id) err-not-found)))
        (asserts! (or (is-eq tx-sender (get homeowner audit)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (map-set improvements { improvement-id: improvement-id }
            { audit-id: audit-id, improvement-type: improvement-type, estimated-cost: estimated-cost, estimated-savings: estimated-savings, payback-period: payback-period, priority: priority })
        (var-set improvement-nonce (+ improvement-id u1))
        (ok improvement-id)
    )
)

(define-public (add-rebate (improvement-id uint) (rebate-program (string-ascii 100)) (rebate-amount uint) (eligibility-req (string-ascii 300)))
    (let ((rebate-id (var-get rebate-nonce)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set rebates { rebate-id: rebate-id }
            { improvement-id: improvement-id, rebate-program: rebate-program, rebate-amount: rebate-amount, eligibility-req: eligibility-req, applied: false })
        (var-set rebate-nonce (+ rebate-id u1))
        (ok rebate-id)
    )
)

(define-public (apply-for-rebate (rebate-id uint))
    (let ((rebate (unwrap! (map-get? rebates { rebate-id: rebate-id }) err-not-found)))
        (map-set rebates { rebate-id: rebate-id } (merge rebate { applied: true }))
        (ok true)
    )
)

(define-public (add-financing-option (audit-id uint) (option-id uint) (financing-type (string-ascii 100)) (provider (string-ascii 100)) (terms (string-ascii 300)) (interest-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set financing-options { audit-id: audit-id, option-id: option-id }
            { financing-type: financing-type, provider: provider, terms: terms, interest-rate: interest-rate })
        (ok true)
    )
)
