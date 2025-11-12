;; Aviation Wildlife Hazard Management System
;; Monitor wildlife activity, coordinate habitat management, track strike incidents,
;; and ensure flight safety through data-driven interventions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-already-exists (err u103))

;; Risk levels
(define-constant risk-low u1)
(define-constant risk-moderate u2)
(define-constant risk-high u3)
(define-constant risk-critical u4)

;; Deterrent types
(define-constant deterrent-acoustic u1)
(define-constant deterrent-visual u2)
(define-constant deterrent-pyrotechnic u3)
(define-constant deterrent-falconry u4)

;; Strike severity
(define-constant severity-minor u1)
(define-constant severity-moderate u2)
(define-constant severity-major u3)
(define-constant severity-catastrophic u4)

;; Data Variables
(define-data-var next-observation-id uint u1)
(define-data-var next-habitat-action-id uint u1)
(define-data-var next-deterrent-id uint u1)
(define-data-var next-strike-id uint u1)
(define-data-var total-observations uint u0)
(define-data-var total-strikes uint u0)

;; Data Maps

;; Wildlife Observations
(define-map wildlife-observations
    { observation-id: uint }
    {
        species: (string-ascii 50),
        population-count: uint,
        location: (string-ascii 100),
        observation-time: uint,
        risk-level: uint,
        observer: principal,
        notes: (string-ascii 200)
    }
)

;; Habitat Management Actions
(define-map habitat-actions
    { action-id: uint }
    {
        action-type: (string-ascii 50),
        location: (string-ascii 100),
        description: (string-ascii 200),
        implemented-date: uint,
        implemented-by: principal,
        effectiveness-score: uint,
        cost: uint
    }
)

;; Deterrent Systems
(define-map deterrent-systems
    { deterrent-id: uint }
    {
        deterrent-type: uint,
        location: (string-ascii 100),
        deployment-date: uint,
        deployed-by: principal,
        active: bool,
        effectiveness-rating: uint,
        maintenance-notes: (string-ascii 200)
    }
)

;; Strike Incidents
(define-map strike-incidents
    { strike-id: uint }
    {
        aircraft-id: (string-ascii 50),
        species: (string-ascii 50),
        location: (string-ascii 100),
        incident-time: uint,
        severity: uint,
        damage-cost: uint,
        reported-by: principal,
        investigation-notes: (string-ascii 300)
    }
)

;; Location Risk Assessments
(define-map location-risks
    { location: (string-ascii 100) }
    {
        current-risk-level: uint,
        observation-count: uint,
        strike-count: uint,
        last-assessment: uint,
        deterrent-count: uint
    }
)

;; Species tracking
(define-map species-tracking
    { species: (string-ascii 50) }
    {
        total-observations: uint,
        total-strikes: uint,
        risk-rating: uint,
        last-sighting: uint
    }
)

;; Read-only functions

(define-read-only (get-observation (observation-id uint))
    (map-get? wildlife-observations { observation-id: observation-id })
)

(define-read-only (get-habitat-action (action-id uint))
    (map-get? habitat-actions { action-id: action-id })
)

(define-read-only (get-deterrent-system (deterrent-id uint))
    (map-get? deterrent-systems { deterrent-id: deterrent-id })
)

(define-read-only (get-strike-incident (strike-id uint))
    (map-get? strike-incidents { strike-id: strike-id })
)

(define-read-only (get-location-risk (location (string-ascii 100)))
    (default-to
        { current-risk-level: risk-low, observation-count: u0, strike-count: u0, last-assessment: u0, deterrent-count: u0 }
        (map-get? location-risks { location: location })
    )
)

(define-read-only (get-species-info (species (string-ascii 50)))
    (default-to
        { total-observations: u0, total-strikes: u0, risk-rating: risk-low, last-sighting: u0 }
        (map-get? species-tracking { species: species })
    )
)

(define-read-only (get-total-observations)
    (var-get total-observations)
)

(define-read-only (get-total-strikes)
    (var-get total-strikes)
)

;; Public functions

;; Log wildlife observation
(define-public (log-observation
    (species (string-ascii 50))
    (population-count uint)
    (location (string-ascii 100))
    (risk-level uint)
    (notes (string-ascii 200)))
    (let
        (
            (observation-id (var-get next-observation-id))
            (current-time block-height)
        )
        ;; Validate risk level
        (asserts! (and (>= risk-level risk-low) (<= risk-level risk-critical)) err-invalid-data)
        (asserts! (> population-count u0) err-invalid-data)
        
        ;; Store observation
        (map-set wildlife-observations
            { observation-id: observation-id }
            {
                species: species,
                population-count: population-count,
                location: location,
                observation-time: current-time,
                risk-level: risk-level,
                observer: tx-sender,
                notes: notes
            }
        )
        
        ;; Update counters
        (var-set next-observation-id (+ observation-id u1))
        (var-set total-observations (+ (var-get total-observations) u1))
        
        ;; Update species tracking
        (update-species-tracking species false)
        
        ;; Update location risk
        (update-location-risk location false)
        
        (ok observation-id)
    )
)

;; Record habitat management action
(define-public (record-habitat-action
    (action-type (string-ascii 50))
    (location (string-ascii 100))
    (description (string-ascii 200))
    (cost uint))
    (let
        (
            (action-id (var-get next-habitat-action-id))
            (current-time block-height)
        )
        (map-set habitat-actions
            { action-id: action-id }
            {
                action-type: action-type,
                location: location,
                description: description,
                implemented-date: current-time,
                implemented-by: tx-sender,
                effectiveness-score: u0,
                cost: cost
            }
        )
        
        (var-set next-habitat-action-id (+ action-id u1))
        (ok action-id)
    )
)

;; Deploy deterrent system
(define-public (deploy-deterrent
    (deterrent-type uint)
    (location (string-ascii 100))
    (maintenance-notes (string-ascii 200)))
    (let
        (
            (deterrent-id (var-get next-deterrent-id))
            (current-time block-height)
        )
        ;; Validate deterrent type
        (asserts! (and (>= deterrent-type deterrent-acoustic) (<= deterrent-type deterrent-falconry)) err-invalid-data)
        
        (map-set deterrent-systems
            { deterrent-id: deterrent-id }
            {
                deterrent-type: deterrent-type,
                location: location,
                deployment-date: current-time,
                deployed-by: tx-sender,
                active: true,
                effectiveness-rating: u0,
                maintenance-notes: maintenance-notes
            }
        )
        
        (var-set next-deterrent-id (+ deterrent-id u1))
        
        ;; Update location deterrent count
        (increment-location-deterrent location)
        
        (ok deterrent-id)
    )
)

;; Report strike incident
(define-public (report-strike
    (aircraft-id (string-ascii 50))
    (species (string-ascii 50))
    (location (string-ascii 100))
    (severity uint)
    (damage-cost uint)
    (investigation-notes (string-ascii 300)))
    (let
        (
            (strike-id (var-get next-strike-id))
            (current-time block-height)
        )
        ;; Validate severity
        (asserts! (and (>= severity severity-minor) (<= severity severity-catastrophic)) err-invalid-data)
        
        (map-set strike-incidents
            { strike-id: strike-id }
            {
                aircraft-id: aircraft-id,
                species: species,
                location: location,
                incident-time: current-time,
                severity: severity,
                damage-cost: damage-cost,
                reported-by: tx-sender,
                investigation-notes: investigation-notes
            }
        )
        
        ;; Update counters
        (var-set next-strike-id (+ strike-id u1))
        (var-set total-strikes (+ (var-get total-strikes) u1))
        
        ;; Update species tracking
        (update-species-tracking species true)
        
        ;; Update location risk
        (update-location-risk location true)
        
        (ok strike-id)
    )
)

;; Update deterrent effectiveness
(define-public (update-deterrent-effectiveness
    (deterrent-id uint)
    (effectiveness-rating uint)
    (active bool))
    (let
        (
            (deterrent (unwrap! (get-deterrent-system deterrent-id) err-not-found))
        )
        ;; Only deployer can update
        (asserts! (is-eq tx-sender (get deployed-by deterrent)) err-unauthorized)
        (asserts! (<= effectiveness-rating u100) err-invalid-data)
        
        (map-set deterrent-systems
            { deterrent-id: deterrent-id }
            (merge deterrent {
                effectiveness-rating: effectiveness-rating,
                active: active
            })
        )
        
        (ok true)
    )
)

;; Private helper functions

(define-private (update-species-tracking (species (string-ascii 50)) (is-strike bool))
    (let
        (
            (current-data (get-species-info species))
            (new-observations (if is-strike 
                (get total-observations current-data)
                (+ (get total-observations current-data) u1)))
            (new-strikes (if is-strike
                (+ (get total-strikes current-data) u1)
                (get total-strikes current-data)))
            (new-risk (calculate-species-risk new-observations new-strikes))
        )
        (map-set species-tracking
            { species: species }
            {
                total-observations: new-observations,
                total-strikes: new-strikes,
                risk-rating: new-risk,
                last-sighting: block-height
            }
        )
    )
)

(define-private (update-location-risk (location (string-ascii 100)) (is-strike bool))
    (let
        (
            (current-data (get-location-risk location))
            (new-observations (if is-strike
                (get observation-count current-data)
                (+ (get observation-count current-data) u1)))
            (new-strikes (if is-strike
                (+ (get strike-count current-data) u1)
                (get strike-count current-data)))
            (new-risk (calculate-location-risk new-observations new-strikes))
        )
        (map-set location-risks
            { location: location }
            {
                current-risk-level: new-risk,
                observation-count: new-observations,
                strike-count: new-strikes,
                last-assessment: block-height,
                deterrent-count: (get deterrent-count current-data)
            }
        )
    )
)

(define-private (increment-location-deterrent (location (string-ascii 100)))
    (let
        (
            (current-data (get-location-risk location))
        )
        (map-set location-risks
            { location: location }
            (merge current-data {
                deterrent-count: (+ (get deterrent-count current-data) u1)
            })
        )
    )
)

(define-private (calculate-species-risk (observations uint) (strikes uint))
    (if (is-eq observations u0)
        risk-low
        (let ((strike-rate (/ (* strikes u100) observations)))
            (if (>= strike-rate u20)
                risk-critical
                (if (>= strike-rate u10)
                    risk-high
                    (if (>= strike-rate u5)
                        risk-moderate
                        risk-low
                    )
                )
            )
        )
    )
)

(define-private (calculate-location-risk (observations uint) (strikes uint))
    (if (is-eq observations u0)
        risk-low
        (let ((strike-rate (/ (* strikes u100) observations)))
            (if (>= strike-rate u15)
                risk-critical
                (if (>= strike-rate u8)
                    risk-high
                    (if (>= strike-rate u3)
                        risk-moderate
                        risk-low
                    )
                )
            )
        )
    )
)

