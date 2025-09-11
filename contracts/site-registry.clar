;; Site Registry Contract
;; Comprehensive registry for archaeological sites with verification, categorization, and monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-invalid-data (err u204))
(define-constant err-verification-failed (err u205))
(define-constant err-insufficient-credentials (err u206))

;; Site status constants
(define-constant status-submitted u1)
(define-constant status-under-review u2)
(define-constant status-verified u3)
(define-constant status-active u4)
(define-constant status-at-risk u5)
(define-constant status-protected u6)
(define-constant status-damaged u7)
(define-constant status-destroyed u8)

;; Priority levels
(define-constant priority-low u1)
(define-constant priority-medium u2)
(define-constant priority-high u3)
(define-constant priority-critical u4)
(define-constant priority-emergency u5)

;; Data Variables
(define-data-var next-site-id uint u1)
(define-data-var total-sites uint u0)
(define-data-var verified-sites uint u0)
(define-data-var active-preservation-projects uint u0)
(define-data-var total-verified-archaeologists uint u0)

;; Data Maps
(define-map archaeological-sites
    uint
    {
        name: (string-ascii 150),
        description: (string-ascii 500),
        location: { latitude: int, longitude: int, country: (string-ascii 50), region: (string-ascii 50) },
        historical-period: (string-ascii 100),
        cultural-significance: (string-ascii 300),
        site-type: (string-ascii 50),
        estimated-age: uint,
        discovery-date: uint,
        current-condition: (string-ascii 100),
        threats: (list 5 (string-ascii 100)),
        preservation-urgency: uint,
        heritage-status: (string-ascii 50),
        accessibility: (string-ascii 100),
        size-hectares: uint,
        status: uint,
        submitted-by: principal,
        verified-by: (optional principal),
        verification-date: (optional uint),
        last-updated: uint,
        funding-received: uint,
        total-funding-needed: uint
    }
)

(define-map site-documentation
    { site-id: uint, doc-type: (string-ascii 50) }
    {
        document-hash: (buff 32),
        document-title: (string-ascii 100),
        upload-date: uint,
        uploaded-by: principal,
        verified: bool,
        access-level: (string-ascii 20), ;; public, restricted, confidential
        file-size: uint,
        metadata: (optional (string-ascii 200))
    }
)

(define-map verified-archaeologists
    principal
    {
        name: (string-ascii 100),
        institution: (string-ascii 100),
        specializations: (list 5 (string-ascii 50)),
        credentials: (list 3 (string-ascii 100)),
        verification-level: uint,
        total-verifications: uint,
        sites-discovered: uint,
        projects-led: uint,
        publications: uint,
        reputation-score: uint,
        active: bool,
        verified-date: uint,
        last-activity: uint
    }
)

(define-map site-monitoring
    { site-id: uint, monitoring-date: uint }
    {
        monitoring-type: (string-ascii 50),
        condition-assessment: (string-ascii 200),
        threat-level: uint,
        recommended-actions: (string-ascii 300),
        monitor: principal,
        evidence-hash: (optional (buff 32)),
        follow-up-required: bool,
        next-monitoring-date: (optional uint)
    }
)

(define-map site-research-permits
    { site-id: uint, researcher: principal }
    {
        permit-type: (string-ascii 50),
        research-purpose: (string-ascii 300),
        start-date: uint,
        end-date: uint,
        approved-by: principal,
        conditions: (optional (string-ascii 200)),
        status: (string-ascii 20),
        findings-submitted: bool
    }
)

(define-map cultural-heritage-categories
    (string-ascii 50)
    {
        category-description: (string-ascii 200),
        unesco-criteria: (optional (string-ascii 100)),
        preservation-requirements: (string-ascii 300),
        typical-threats: (list 3 (string-ascii 100)),
        funding-priority: uint
    }
)

(define-map site-collaborations
    { site-id: uint, organization: (string-ascii 100) }
    {
        collaboration-type: (string-ascii 50),
        start-date: uint,
        contribution-type: (string-ascii 100),
        funding-amount: uint,
        contact-person: (optional principal),
        active: bool,
        achievements: (optional (string-ascii 200))
    }
)

(define-map site-visitor-data
    { site-id: uint, year: uint }
    {
        visitor-count: uint,
        tourism-revenue: uint,
        educational-visits: uint,
        research-visits: uint,
        impact-assessment: (optional (string-ascii 200))
    }
)

(define-map emergency-alerts
    { site-id: uint, alert-id: uint }
    {
        alert-type: (string-ascii 50),
        severity: uint,
        description: (string-ascii 300),
        reported-by: principal,
        timestamp: uint,
        response-required: bool,
        response-deadline: (optional uint),
        resolved: bool,
        resolution-notes: (optional (string-ascii 200))
    }
)

;; Private Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (generate-site-id)
    (let (
        (id (var-get next-site-id))
    )
        (var-set next-site-id (+ id u1))
        id
    )
)

(define-private (is-verified-archaeologist (archaeologist principal))
    (match (map-get? verified-archaeologists archaeologist)
        archaeologist-info (get active archaeologist-info)
        false
    )
)

(define-private (is-valid-status (status uint))
    (and (>= status status-submitted) (<= status status-destroyed))
)

(define-private (is-valid-priority (priority uint))
    (and (>= priority priority-low) (<= priority priority-emergency))
)

(define-private (calculate-preservation-score (urgency uint) (significance uint) (condition uint))
    (+ (* urgency u40) (* significance u35) (* condition u25))
)

(define-private (update-archaeologist-activity (archaeologist principal))
    (match (map-get? verified-archaeologists archaeologist)
        existing-data
        (let (
            (updated-data (merge existing-data {
                last-activity: burn-block-height,
                total-verifications: (+ (get total-verifications existing-data) u1)
            }))
        )
            (map-set verified-archaeologists archaeologist updated-data)
            true
        )
        false
    )
)

;; Public Functions

;; Register new archaeological site
(define-public (register-site
    (name (string-ascii 150))
    (description (string-ascii 500))
    (latitude int)
    (longitude int)
    (country (string-ascii 50))
    (region (string-ascii 50))
    (historical-period (string-ascii 100))
    (cultural-significance (string-ascii 300))
    (site-type (string-ascii 50))
    (estimated-age uint)
    (current-condition (string-ascii 100))
    (threats (list 5 (string-ascii 100)))
    (preservation-urgency uint)
    (total-funding-needed uint)
)
    (let (
        (site-id (generate-site-id))
        (site-record {
            name: name,
            description: description,
            location: { latitude: latitude, longitude: longitude, country: country, region: region },
            historical-period: historical-period,
            cultural-significance: cultural-significance,
            site-type: site-type,
            estimated-age: estimated-age,
            discovery-date: burn-block-height,
            current-condition: current-condition,
            threats: threats,
            preservation-urgency: preservation-urgency,
            heritage-status: "pending-assessment",
            accessibility: "to-be-determined",
            size-hectares: u0, ;; To be updated later
            status: status-submitted,
            submitted-by: tx-sender,
            verified-by: none,
            verification-date: none,
            last-updated: burn-block-height,
            funding-received: u0,
            total-funding-needed: total-funding-needed
        })
    )
        (asserts! (is-valid-priority preservation-urgency) err-invalid-data)
        (asserts! (> total-funding-needed u0) err-invalid-data)
        
        (map-set archaeological-sites site-id site-record)
        (var-set total-sites (+ (var-get total-sites) u1))
        
        (print { action: "site-registered", site-id: site-id, name: name, submitted-by: tx-sender })
        (ok site-id)
    )
)

;; Verify archaeological site (archaeologists only)
(define-public (verify-site
    (site-id uint)
    (verification-notes (string-ascii 300))
    (heritage-status (string-ascii 50))
    (accessibility (string-ascii 100))
    (size-hectares uint)
)
    (let (
        (site (unwrap! (map-get? archaeological-sites site-id) err-not-found))
        (updated-site (merge site {
            status: status-verified,
            verified-by: (some tx-sender),
            verification-date: (some burn-block-height),
            heritage-status: heritage-status,
            accessibility: accessibility,
            size-hectares: size-hectares,
            last-updated: burn-block-height
        }))
    )
        (asserts! (is-verified-archaeologist tx-sender) err-unauthorized)
        (asserts! (is-eq (get status site) status-submitted) err-invalid-data)
        
        (map-set archaeological-sites site-id updated-site)
        (update-archaeologist-activity tx-sender)
        (var-set verified-sites (+ (var-get verified-sites) u1))
        
        (print { action: "site-verified", site-id: site-id, verifier: tx-sender })
        (ok true)
    )
)

;; Register verified archaeologist
(define-public (register-archaeologist
    (applicant principal)
    (name (string-ascii 100))
    (institution (string-ascii 100))
    (specializations (list 5 (string-ascii 50)))
    (credentials (list 3 (string-ascii 100)))
    (verification-level uint)
)
    (let (
        (archaeologist-record {
            name: name,
            institution: institution,
            specializations: specializations,
            credentials: credentials,
            verification-level: verification-level,
            total-verifications: u0,
            sites-discovered: u0,
            projects-led: u0,
            publications: u0,
            reputation-score: u100, ;; Starting reputation
            active: true,
            verified-date: burn-block-height,
            last-activity: burn-block-height
        })
    )
        (asserts! (is-owner) err-owner-only) ;; Only contract owner can verify archaeologists
        (asserts! (is-none (map-get? verified-archaeologists applicant)) err-already-exists)
        (asserts! (<= verification-level u10) err-invalid-data)
        
        (map-set verified-archaeologists applicant archaeologist-record)
        (var-set total-verified-archaeologists (+ (var-get total-verified-archaeologists) u1))
        
        (print { action: "archaeologist-verified", archaeologist: applicant, institution: institution })
        (ok true)
    )
)

;; Add site documentation
(define-public (add-site-documentation
    (site-id uint)
    (doc-type (string-ascii 50))
    (document-hash (buff 32))
    (document-title (string-ascii 100))
    (access-level (string-ascii 20))
    (file-size uint)
    (metadata (optional (string-ascii 200)))
)
    (let (
        (site (unwrap! (map-get? archaeological-sites site-id) err-not-found))
        (doc-record {
            document-hash: document-hash,
            document-title: document-title,
            upload-date: burn-block-height,
            uploaded-by: tx-sender,
            verified: false,
            access-level: access-level,
            file-size: file-size,
            metadata: metadata
        })
    )
        ;; Check if user has permission to add documentation
        (asserts! (or 
            (is-eq tx-sender (get submitted-by site))
            (is-verified-archaeologist tx-sender)
            (is-owner)
        ) err-unauthorized)
        
        (map-set site-documentation { site-id: site-id, doc-type: doc-type } doc-record)
        
        (print { action: "documentation-added", site-id: site-id, doc-type: doc-type, uploader: tx-sender })
        (ok true)
    )
)

;; Submit site monitoring report
(define-public (submit-monitoring-report
    (site-id uint)
    (monitoring-type (string-ascii 50))
    (condition-assessment (string-ascii 200))
    (threat-level uint)
    (recommended-actions (string-ascii 300))
    (evidence-hash (optional (buff 32)))
    (follow-up-required bool)
)
    (let (
        (site (unwrap! (map-get? archaeological-sites site-id) err-not-found))
        (monitoring-record {
            monitoring-type: monitoring-type,
            condition-assessment: condition-assessment,
            threat-level: threat-level,
            recommended-actions: recommended-actions,
            monitor: tx-sender,
            evidence-hash: evidence-hash,
            follow-up-required: follow-up-required,
            next-monitoring-date: (if follow-up-required (some (+ burn-block-height u4320)) none) ;; 30 days
        })
    )
        (asserts! (or (is-verified-archaeologist tx-sender) (is-owner)) err-unauthorized)
        (asserts! (<= threat-level u10) err-invalid-data)
        
        (map-set site-monitoring { site-id: site-id, monitoring-date: burn-block-height } monitoring-record)
        
        ;; Update site status based on threat level
        (begin
            (if (>= threat-level u8)
                (map-set archaeological-sites site-id (merge site { status: status-at-risk, last-updated: burn-block-height }))
                true
            )
            (if (>= threat-level u8)
                (print { action: "site-status-updated", site-id: site-id, new-status: "at-risk", threat-level: threat-level })
                (print { action: "monitoring-normal", site-id: site-id, new-status: "normal", threat-level: threat-level })
            )
        )
        
        (print { action: "monitoring-report-submitted", site-id: site-id, monitor: tx-sender, threat-level: threat-level })
        (ok true)
    )
)

;; Issue research permit
(define-public (issue-research-permit
    (site-id uint)
    (researcher principal)
    (permit-type (string-ascii 50))
    (research-purpose (string-ascii 300))
    (duration-days uint)
    (conditions (optional (string-ascii 200)))
)
    (let (
        (site (unwrap! (map-get? archaeological-sites site-id) err-not-found))
        (permit-record {
            permit-type: permit-type,
            research-purpose: research-purpose,
            start-date: burn-block-height,
            end-date: (+ burn-block-height (* duration-days u144)), ;; Approximate blocks per day
            approved-by: tx-sender,
            conditions: conditions,
            status: "active",
            findings-submitted: false
        })
    )
        (asserts! (or (is-verified-archaeologist tx-sender) (is-owner)) err-unauthorized)
        (asserts! (is-eq (get status site) status-verified) err-invalid-data)
        (asserts! (> duration-days u0) err-invalid-data)
        
        (map-set site-research-permits { site-id: site-id, researcher: researcher } permit-record)
        
        (print { action: "research-permit-issued", site-id: site-id, researcher: researcher, approved-by: tx-sender })
        (ok true)
    )
)

;; Create emergency alert for site
(define-public (create-emergency-alert
    (site-id uint)
    (alert-id uint)
    (alert-type (string-ascii 50))
    (severity uint)
    (description (string-ascii 300))
    (response-deadline (optional uint))
)
    (let (
        (site (unwrap! (map-get? archaeological-sites site-id) err-not-found))
        (alert-record {
            alert-type: alert-type,
            severity: severity,
            description: description,
            reported-by: tx-sender,
            timestamp: burn-block-height,
            response-required: (>= severity u7),
            response-deadline: response-deadline,
            resolved: false,
            resolution-notes: none
        })
    )
        (asserts! (<= severity u10) err-invalid-data)
        
        (map-set emergency-alerts { site-id: site-id, alert-id: alert-id } alert-record)
        
        ;; Update site status if severity is high
        (if (>= severity u8)
            (map-set archaeological-sites site-id (merge site { status: status-at-risk, last-updated: burn-block-height }))
            true
        )
        
        (print { action: "emergency-alert-created", site-id: site-id, alert-id: alert-id, severity: severity })
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-site (site-id uint))
    (map-get? archaeological-sites site-id)
)

(define-read-only (get-site-documentation (site-id uint) (doc-type (string-ascii 50)))
    (map-get? site-documentation { site-id: site-id, doc-type: doc-type })
)

(define-read-only (get-archaeologist (archaeologist principal))
    (map-get? verified-archaeologists archaeologist)
)

(define-read-only (get-monitoring-report (site-id uint) (monitoring-date uint))
    (map-get? site-monitoring { site-id: site-id, monitoring-date: monitoring-date })
)

(define-read-only (get-research-permit (site-id uint) (researcher principal))
    (map-get? site-research-permits { site-id: site-id, researcher: researcher })
)

(define-read-only (get-emergency-alert (site-id uint) (alert-id uint))
    (map-get? emergency-alerts { site-id: site-id, alert-id: alert-id })
)

(define-read-only (get-registry-statistics)
    {
        total-sites: (var-get total-sites),
        verified-sites: (var-get verified-sites),
        active-projects: (var-get active-preservation-projects),
        verified-archaeologists: (var-get total-verified-archaeologists)
    }
)

(define-read-only (calculate-site-priority-score (site-id uint))
    (match (map-get? archaeological-sites site-id)
        site (calculate-preservation-score
            (get preservation-urgency site)
            u5 ;; Placeholder for cultural significance score
            u5 ;; Placeholder for condition score
        )
        u0
    )
)

(define-read-only (is-site-verified (site-id uint))
    (match (map-get? archaeological-sites site-id)
        site (is-eq (get status site) status-verified)
        false
    )
)


;; title: site-registry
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

