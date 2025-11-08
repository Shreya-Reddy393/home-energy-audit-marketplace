;; contractor-marketplace
;; Contractor listings, bidding, project management, and energy tracking

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u910))
(define-constant err-not-found (err u911))
(define-constant err-unauthorized (err u912))

(define-data-var contractor-nonce uint u0)
(define-data-var bid-nonce uint u0)
(define-data-var project-nonce uint u0)

(define-map contractors
    { contractor-id: uint }
    { contractor: principal, name: (string-ascii 100), license: (string-ascii 50), specialties: (string-ascii 300), rating: uint, projects-completed: uint, verified: bool }
)

(define-map bids
    { bid-id: uint }
    { contractor-id: uint, improvement-id: uint, bid-amount: uint, timeline-days: uint, warranty-years: uint, accepted: bool, submitted-at: uint }
)

(define-map projects
    { project-id: uint }
    { homeowner: principal, contractor-id: uint, improvement-id: uint, contract-amount: uint, start-date: uint, completion-date: (optional uint), status: uint, paid: bool }
)

(define-map energy-tracking
    { project-id: uint, period: uint }
    { energy-before: uint, energy-after: uint, savings-amount: uint, verified: bool }
)

(define-map warranties
    { project-id: uint }
    { warranty-years: uint, coverage-description: (string-ascii 500), expiry-date: uint, active: bool }
)

(define-read-only (get-contractor (contractor-id uint))
    (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-bid (bid-id uint))
    (map-get? bids { bid-id: bid-id })
)

(define-read-only (get-project (project-id uint))
    (map-get? projects { project-id: project-id })
)

(define-public (register-contractor (name (string-ascii 100)) (license (string-ascii 50)) (specialties (string-ascii 300)))
    (let ((contractor-id (var-get contractor-nonce)))
        (map-set contractors { contractor-id: contractor-id }
            { contractor: tx-sender, name: name, license: license, specialties: specialties, rating: u0, projects-completed: u0, verified: false })
        (var-set contractor-nonce (+ contractor-id u1))
        (ok contractor-id)
    )
)

(define-public (verify-contractor (contractor-id uint))
    (let ((contractor (unwrap! (get-contractor contractor-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set contractors { contractor-id: contractor-id } (merge contractor { verified: true }))
        (ok true)
    )
)

(define-public (submit-bid (contractor-id uint) (improvement-id uint) (bid-amount uint) (timeline-days uint) (warranty-years uint))
    (let ((bid-id (var-get bid-nonce)) (contractor (unwrap! (get-contractor contractor-id) err-not-found)))
        (asserts! (is-eq tx-sender (get contractor contractor)) err-unauthorized)
        (asserts! (get verified contractor) err-unauthorized)
        (map-set bids { bid-id: bid-id }
            { contractor-id: contractor-id, improvement-id: improvement-id, bid-amount: bid-amount, timeline-days: timeline-days, warranty-years: warranty-years, accepted: false, submitted-at: stacks-block-height })
        (var-set bid-nonce (+ bid-id u1))
        (ok bid-id)
    )
)

(define-public (accept-bid (bid-id uint))
    (let ((bid (unwrap! (get-bid bid-id) err-not-found)) (project-id (var-get project-nonce)))
        (map-set bids { bid-id: bid-id } (merge bid { accepted: true }))
        (map-set projects { project-id: project-id }
            { homeowner: tx-sender, contractor-id: (get contractor-id bid), improvement-id: (get improvement-id bid), contract-amount: (get bid-amount bid), start-date: stacks-block-height, completion-date: none, status: u0, paid: false })
        (var-set project-nonce (+ project-id u1))
        (ok project-id)
    )
)

(define-public (complete-project (project-id uint))
    (let ((project (unwrap! (get-project project-id) err-not-found)) (contractor (unwrap! (get-contractor (get contractor-id project)) err-not-found)))
        (asserts! (is-eq tx-sender (get contractor contractor)) err-unauthorized)
        (map-set projects { project-id: project-id } (merge project { completion-date: (some stacks-block-height), status: u2 }))
        (map-set contractors { contractor-id: (get contractor-id project) }
            (merge contractor { projects-completed: (+ (get projects-completed contractor) u1) }))
        (ok true)
    )
)

(define-public (record-energy-savings (project-id uint) (period uint) (energy-before uint) (energy-after uint) (savings-amount uint))
    (begin
        (asserts! (is-some (get-project project-id)) err-not-found)
        (map-set energy-tracking { project-id: project-id, period: period }
            { energy-before: energy-before, energy-after: energy-after, savings-amount: savings-amount, verified: false })
        (ok true)
    )
)

(define-public (verify-savings (project-id uint) (period uint))
    (let ((tracking (unwrap! (map-get? energy-tracking { project-id: project-id, period: period }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set energy-tracking { project-id: project-id, period: period } (merge tracking { verified: true }))
        (ok true)
    )
)

(define-public (add-warranty (project-id uint) (warranty-years uint) (coverage-description (string-ascii 500)) (expiry-date uint))
    (let ((project (unwrap! (get-project project-id) err-not-found)) (contractor (unwrap! (get-contractor (get contractor-id project)) err-not-found)))
        (asserts! (is-eq tx-sender (get contractor contractor)) err-unauthorized)
        (map-set warranties { project-id: project-id }
            { warranty-years: warranty-years, coverage-description: coverage-description, expiry-date: expiry-date, active: true })
        (ok true)
    )
)
