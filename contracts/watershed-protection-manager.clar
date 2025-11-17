;; Watershed Protection Manager
;; Platform for water quality monitoring and watershed conservation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))

;; Data Variables
(define-data-var total-monitoring-sites uint u0)
(define-data-var total-scientists uint u0)
(define-data-var total-measurements uint u0)
(define-data-var total-projects uint u0)
(define-data-var next-event-id uint u1)

;; Data Maps
(define-map monitoring-sites uint {
    location: (string-ascii 100),
    water-body: (string-ascii 100),
    site-type: (string-ascii 50),
    coordinator: principal,
    established-at: uint,
    active: bool,
    total-measurements: uint
})

(define-map water-quality-measurements uint {
    site-id: uint,
    measured-by: principal,
    ph-level: uint,
    temperature: uint,
    dissolved-oxygen: uint,
    turbidity: uint,
    measured-at: uint,
    verified: bool
})

(define-map community-scientists principal {
    name: (string-ascii 50),
    registered-at: uint,
    measurements-taken: uint,
    sites-monitored: uint,
    training-level: (string-ascii 30),
    certified: bool
})

(define-map restoration-projects uint {
    title: (string-ascii 100),
    description: (string-ascii 500),
    project-type: (string-ascii 50),
    coordinator: principal,
    target-area-sqm: uint,
    current-area-sqm: uint,
    volunteer-hours: uint,
    start-date: uint,
    status: (string-ascii 20)
})

(define-map project-volunteers {project-id: uint, volunteer: principal} uint)

(define-map education-events uint {
    title: (string-ascii 100),
    event-type: (string-ascii 50),
    organizer: principal,
    capacity: uint,
    registered: uint,
    date: uint,
    active: bool
})

(define-map event-registrations {event-id: uint, participant: principal} bool)

(define-map advocacy-campaigns uint {
    title: (string-ascii 100),
    description: (string-ascii 300),
    campaign-type: (string-ascii 50),
    organizer: principal,
    supporters: uint,
    start-date: uint,
    active: bool
})

;; Read-only functions
(define-read-only (get-monitoring-site (site-id uint))
    (map-get? monitoring-sites site-id)
)

(define-read-only (get-measurement (measurement-id uint))
    (map-get? water-quality-measurements measurement-id)
)

(define-read-only (get-scientist (scientist principal))
    (map-get? community-scientists scientist)
)

(define-read-only (get-project (project-id uint))
    (map-get? restoration-projects project-id)
)

(define-read-only (get-event (event-id uint))
    (map-get? education-events event-id)
)

(define-read-only (get-total-sites)
    (var-get total-monitoring-sites)
)

(define-read-only (get-total-scientists)
    (var-get total-scientists)
)

(define-read-only (is-registered (event-id uint) (participant principal))
    (default-to false (map-get? event-registrations {event-id: event-id, participant: participant}))
)

;; Public functions

;; Establish monitoring site
(define-public (establish-site
    (location (string-ascii 100))
    (water-body (string-ascii 100))
    (site-type (string-ascii 50)))
    (begin
        (let ((site-id (+ (var-get total-monitoring-sites) u1)))
            (map-set monitoring-sites site-id {
                location: location,
                water-body: water-body,
                site-type: site-type,
                coordinator: tx-sender,
                established-at: stacks-block-height,
                active: true,
                total-measurements: u0
            })
            (var-set total-monitoring-sites site-id)
            (ok site-id)
        )
    )
)

;; Register as community scientist
(define-public (register-scientist (name (string-ascii 50)) (training-level (string-ascii 30)))
    (begin
        (asserts! (is-none (map-get? community-scientists tx-sender)) ERR_ALREADY_EXISTS)
        (map-set community-scientists tx-sender {
            name: name,
            registered-at: stacks-block-height,
            measurements-taken: u0,
            sites-monitored: u0,
            training-level: training-level,
            certified: false
        })
        (var-set total-scientists (+ (var-get total-scientists) u1))
        (ok true)
    )
)

;; Submit water quality measurement
(define-public (submit-measurement
    (site-id uint)
    (ph-level uint)
    (temperature uint)
    (dissolved-oxygen uint)
    (turbidity uint))
    (let (
        (site (unwrap! (map-get? monitoring-sites site-id) ERR_NOT_FOUND))
        (scientist (unwrap! (map-get? community-scientists tx-sender) ERR_UNAUTHORIZED))
        (measurement-id (+ (var-get total-measurements) u1))
    )
        (asserts! (get active site) ERR_INVALID_DATA)
        
        (map-set water-quality-measurements measurement-id {
            site-id: site-id,
            measured-by: tx-sender,
            ph-level: ph-level,
            temperature: temperature,
            dissolved-oxygen: dissolved-oxygen,
            turbidity: turbidity,
            measured-at: stacks-block-height,
            verified: false
        })
        
        (map-set monitoring-sites site-id (merge site {
            total-measurements: (+ (get total-measurements site) u1)
        }))
        
        (map-set community-scientists tx-sender (merge scientist {
            measurements-taken: (+ (get measurements-taken scientist) u1)
        }))
        
        (var-set total-measurements measurement-id)
        (ok measurement-id)
    )
)

;; Create restoration project
(define-public (create-restoration-project
    (title (string-ascii 100))
    (description (string-ascii 500))
    (project-type (string-ascii 50))
    (target-area-sqm uint))
    (begin
        (asserts! (> target-area-sqm u0) ERR_INVALID_DATA)
        (let ((project-id (+ (var-get total-projects) u1)))
            (map-set restoration-projects project-id {
                title: title,
                description: description,
                project-type: project-type,
                coordinator: tx-sender,
                target-area-sqm: target-area-sqm,
                current-area-sqm: u0,
                volunteer-hours: u0,
                start-date: stacks-block-height,
                status: "planning"
            })
            (var-set total-projects project-id)
            (ok project-id)
        )
    )
)

;; Volunteer for project
(define-public (volunteer-for-project (project-id uint) (hours uint))
    (let (
        (project (unwrap! (map-get? restoration-projects project-id) ERR_NOT_FOUND))
        (current-hours (default-to u0 (map-get? project-volunteers {project-id: project-id, volunteer: tx-sender})))
    )
        (map-set project-volunteers {project-id: project-id, volunteer: tx-sender}
            (+ current-hours hours)
        )
        
        (map-set restoration-projects project-id (merge project {
            volunteer-hours: (+ (get volunteer-hours project) hours)
        }))
        (ok true)
    )
)

;; Create education event
(define-public (create-education-event
    (title (string-ascii 100))
    (event-type (string-ascii 50))
    (capacity uint)
    (date uint))
    (begin
        (asserts! (> capacity u0) ERR_INVALID_DATA)
        (let ((event-id (var-get next-event-id)))
            (map-set education-events event-id {
                title: title,
                event-type: event-type,
                organizer: tx-sender,
                capacity: capacity,
                registered: u0,
                date: date,
                active: true
            })
            (var-set next-event-id (+ event-id u1))
            (ok event-id)
        )
    )
)

;; Register for event
(define-public (register-for-event (event-id uint))
    (let ((event (unwrap! (map-get? education-events event-id) ERR_NOT_FOUND)))
        (asserts! (get active event) ERR_INVALID_DATA)
        (asserts! (< (get registered event) (get capacity event)) ERR_INVALID_DATA)
        (asserts! (not (is-registered event-id tx-sender)) ERR_ALREADY_EXISTS)
        
        (map-set education-events event-id (merge event {
            registered: (+ (get registered event) u1)
        }))
        
        (map-set event-registrations {event-id: event-id, participant: tx-sender} true)
        (ok true)
    )
)

;; Verify measurement (coordinator only)
(define-public (verify-measurement (measurement-id uint))
    (let ((measurement (unwrap! (map-get? water-quality-measurements measurement-id) ERR_NOT_FOUND)))
        (map-set water-quality-measurements measurement-id (merge measurement {
            verified: true
        }))
        (ok true)
    )
)

;; Certify scientist
(define-public (certify-scientist (scientist principal))
    (let ((scientist-data (unwrap! (map-get? community-scientists scientist) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        
        (map-set community-scientists scientist (merge scientist-data {
            certified: true
        }))
        (ok true)
    )
)

;; Update project progress
(define-public (update-project-progress (project-id uint) (area-completed uint))
    (let ((project (unwrap! (map-get? restoration-projects project-id) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get coordinator project)) ERR_UNAUTHORIZED)
        
        (map-set restoration-projects project-id (merge project {
            current-area-sqm: area-completed
        }))
        (ok true)
    )
)

;; Launch advocacy campaign
(define-public (launch-campaign
    (title (string-ascii 100))
    (description (string-ascii 300))
    (campaign-type (string-ascii 50)))
    (begin
        (let ((campaign-id (var-get next-event-id)))
            (map-set advocacy-campaigns campaign-id {
                title: title,
                description: description,
                campaign-type: campaign-type,
                organizer: tx-sender,
                supporters: u0,
                start-date: stacks-block-height,
                active: true
            })
            (var-set next-event-id (+ campaign-id u1))
            (ok campaign-id)
        )
    )
)
