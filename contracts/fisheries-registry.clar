;; title: fisheries-registry
;; version: 1.0.0
;; summary: Blockchain-based fisheries vessel registration and quota management system
;; description: Smart contract for managing fishing vessel registration, licensing, quota allocation, and compliance tracking

;; =================================================================
;; CONSTANTS - Error codes and system limits
;; =================================================================

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_VESSEL_NOT_FOUND (err u101))
(define-constant ERR_VESSEL_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_LICENSE (err u103))
(define-constant ERR_QUOTA_EXCEEDED (err u104))
(define-constant ERR_INVALID_OPERATOR (err u105))
(define-constant ERR_LICENSE_EXPIRED (err u106))
(define-constant ERR_INVALID_QUOTA (err u107))
(define-constant ERR_VESSEL_SUSPENDED (err u108))

(define-constant MAX_QUOTA_PER_VESSEL u10000000) ;; Maximum quota in kg (10,000 tons)
(define-constant MIN_VESSEL_LENGTH u5) ;; Minimum vessel length in meters
(define-constant MAX_VESSEL_LENGTH u300) ;; Maximum vessel length in meters
(define-constant CONTRACT_OWNER tx-sender)

;; =================================================================
;; DATA VARIABLES - Global state management
;; =================================================================

(define-data-var total-registered-vessels uint u0)
(define-data-var total-active-vessels uint u0)
(define-data-var total-quota-allocated uint u0)
(define-data-var registration-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var contract-paused bool false)

;; =================================================================
;; DATA MAPS - Core vessel and quota management
;; =================================================================

;; Vessel registration data structure
(define-map vessels
    { vessel-id: (string-ascii 64) }
    {
        owner: principal,
        vessel-name: (string-ascii 128),
        license-number: (string-ascii 64),
        vessel-length: uint,
        vessel-type: (string-ascii 32),
        registration-date: uint,
        license-expiry: uint,
        is-active: bool,
        is-suspended: bool,
        total-quota-allocated: uint,
        quota-used: uint,
        violation-count: uint
    }
)

;; Operator credentials and certifications
(define-map vessel-operators
    { vessel-id: (string-ascii 64), operator: principal }
    {
        operator-name: (string-ascii 128),
        certification-level: (string-ascii 32),
        certification-expiry: uint,
        is-authorized: bool
    }
)

;; Species-specific quota allocations
(define-map vessel-quotas
    { vessel-id: (string-ascii 64), species: (string-ascii 64) }
    {
        allocated-quota: uint,
        used-quota: uint,
        quota-expiry: uint,
        is-transferable: bool
    }
)

;; Vessel inspection and compliance records
(define-map vessel-inspections
    { vessel-id: (string-ascii 64), inspection-id: uint }
    {
        inspector: principal,
        inspection-date: uint,
        compliance-score: uint,
        violations-found: uint,
        notes: (string-ascii 256),
        next-inspection-due: uint
    }
)

;; Fleet management for fishing companies
(define-map company-fleets
    { company: principal }
    {
        company-name: (string-ascii 128),
        total-vessels: uint,
        active-vessels: uint,
        total-quota: uint,
        compliance-rating: uint,
        registration-date: uint
    }
)

;; =================================================================
;; PUBLIC FUNCTIONS - Core vessel management operations
;; =================================================================

;; Register a new fishing vessel with complete documentation
(define-public (register-vessel 
    (vessel-id (string-ascii 64))
    (vessel-name (string-ascii 128))
    (license-number (string-ascii 64))
    (vessel-length uint)
    (vessel-type (string-ascii 32))
    (license-expiry uint)
)
    (begin
        (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? vessels { vessel-id: vessel-id })) ERR_VESSEL_ALREADY_EXISTS)
        (asserts! (and (>= vessel-length MIN_VESSEL_LENGTH) (<= vessel-length MAX_VESSEL_LENGTH)) ERR_INVALID_LICENSE)
        (asserts! (> license-expiry stacks-block-height) ERR_INVALID_LICENSE)
        
        ;; Store vessel registration data
        (map-set vessels 
            { vessel-id: vessel-id }
            {
                owner: tx-sender,
                vessel-name: vessel-name,
                license-number: license-number,
                vessel-length: vessel-length,
                vessel-type: vessel-type,
                registration-date: stacks-block-height,
                license-expiry: license-expiry,
                is-active: true,
                is-suspended: false,
                total-quota-allocated: u0,
                quota-used: u0,
                violation-count: u0
            }
        )
        
        ;; Update global counters
        (var-set total-registered-vessels (+ (var-get total-registered-vessels) u1))
        (var-set total-active-vessels (+ (var-get total-active-vessels) u1))
        
        (print {
            event: "vessel-registered",
            vessel-id: vessel-id,
            owner: tx-sender,
            registration-date: stacks-block-height
        })
        
        (ok true)
    )
)

;; Add authorized operator to a vessel
(define-public (add-vessel-operator
    (vessel-id (string-ascii 64))
    (operator principal)
    (operator-name (string-ascii 128))
    (certification-level (string-ascii 32))
    (certification-expiry uint)
)
    (let ((vessel-data (unwrap! (map-get? vessels { vessel-id: vessel-id }) ERR_VESSEL_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner vessel-data)) ERR_NOT_AUTHORIZED)
        (asserts! (> certification-expiry stacks-block-height) ERR_INVALID_LICENSE)
        
        (map-set vessel-operators
            { vessel-id: vessel-id, operator: operator }
            {
                operator-name: operator-name,
                certification-level: certification-level,
                certification-expiry: certification-expiry,
                is-authorized: true
            }
        )
        
        (print {
            event: "operator-added",
            vessel-id: vessel-id,
            operator: operator,
            certification-level: certification-level
        })
        
        (ok true)
    )
)

;; Allocate species-specific quota to a vessel
(define-public (allocate-quota
    (vessel-id (string-ascii 64))
    (species (string-ascii 64))
    (quota-amount uint)
    (quota-expiry uint)
    (is-transferable bool)
)
    (let ((vessel-data (unwrap! (map-get? vessels { vessel-id: vessel-id }) ERR_VESSEL_NOT_FOUND)))
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get owner vessel-data))) ERR_NOT_AUTHORIZED)
        (asserts! (get is-active vessel-data) ERR_VESSEL_SUSPENDED)
        (asserts! (not (get is-suspended vessel-data)) ERR_VESSEL_SUSPENDED)
        (asserts! (<= quota-amount MAX_QUOTA_PER_VESSEL) ERR_INVALID_QUOTA)
        (asserts! (> quota-expiry stacks-block-height) ERR_INVALID_QUOTA)
        
        ;; Set species quota allocation
        (map-set vessel-quotas
            { vessel-id: vessel-id, species: species }
            {
                allocated-quota: quota-amount,
                used-quota: u0,
                quota-expiry: quota-expiry,
                is-transferable: is-transferable
            }
        )
        
        ;; Update vessel's total quota
        (map-set vessels
            { vessel-id: vessel-id }
            (merge vessel-data { total-quota-allocated: (+ (get total-quota-allocated vessel-data) quota-amount) })
        )
        
        ;; Update global quota tracking
        (var-set total-quota-allocated (+ (var-get total-quota-allocated) quota-amount))
        
        (print {
            event: "quota-allocated",
            vessel-id: vessel-id,
            species: species,
            quota-amount: quota-amount,
            quota-expiry: quota-expiry
        })
        
        (ok true)
    )
)

;; Update vessel quota usage (called by catch-tracking contract)
(define-public (update-quota-usage
    (vessel-id (string-ascii 64))
    (species (string-ascii 64))
    (catch-weight uint)
)
    (let (
        (vessel-data (unwrap! (map-get? vessels { vessel-id: vessel-id }) ERR_VESSEL_NOT_FOUND))
        (quota-data (unwrap! (map-get? vessel-quotas { vessel-id: vessel-id, species: species }) ERR_INVALID_QUOTA))
        (new-used-quota (+ (get used-quota quota-data) catch-weight))
    )
        ;; Verify vessel is authorized and active
        (asserts! (get is-active vessel-data) ERR_VESSEL_SUSPENDED)
        (asserts! (not (get is-suspended vessel-data)) ERR_VESSEL_SUSPENDED)
        
        ;; Check quota limits
        (asserts! (<= new-used-quota (get allocated-quota quota-data)) ERR_QUOTA_EXCEEDED)
        (asserts! (> (get quota-expiry quota-data) stacks-block-height) ERR_LICENSE_EXPIRED)
        
        ;; Update quota usage
        (map-set vessel-quotas
            { vessel-id: vessel-id, species: species }
            (merge quota-data { used-quota: new-used-quota })
        )
        
        ;; Update vessel's total usage
        (map-set vessels
            { vessel-id: vessel-id }
            (merge vessel-data { quota-used: (+ (get quota-used vessel-data) catch-weight) })
        )
        
        (print {
            event: "quota-updated",
            vessel-id: vessel-id,
            species: species,
            catch-weight: catch-weight,
            remaining-quota: (- (get allocated-quota quota-data) new-used-quota)
        })
        
        (ok true)
    )
)

;; Suspend vessel operations (emergency function)
(define-public (suspend-vessel (vessel-id (string-ascii 64)) (reason (string-ascii 256)))
    (let ((vessel-data (unwrap! (map-get? vessels { vessel-id: vessel-id }) ERR_VESSEL_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        
        (map-set vessels
            { vessel-id: vessel-id }
            (merge vessel-data { is-suspended: true, is-active: false })
        )
        
        (var-set total-active-vessels (- (var-get total-active-vessels) u1))
        
        (print {
            event: "vessel-suspended",
            vessel-id: vessel-id,
            reason: reason,
            suspended-by: tx-sender
        })
        
        (ok true)
    )
)

;; =================================================================
;; READ-ONLY FUNCTIONS - Data retrieval and verification
;; =================================================================

;; Get complete vessel information
(define-read-only (get-vessel-info (vessel-id (string-ascii 64)))
    (map-get? vessels { vessel-id: vessel-id })
)

;; Get vessel quota information for specific species
(define-read-only (get-vessel-quota (vessel-id (string-ascii 64)) (species (string-ascii 64)))
    (map-get? vessel-quotas { vessel-id: vessel-id, species: species })
)

;; Verify if operator is authorized for vessel
(define-read-only (is-authorized-operator (vessel-id (string-ascii 64)) (operator principal))
    (match (map-get? vessel-operators { vessel-id: vessel-id, operator: operator })
        operator-data (and 
            (get is-authorized operator-data)
            (> (get certification-expiry operator-data) stacks-block-height)
        )
        false
    )
)

;; Check if vessel can make a catch (quota availability)
(define-read-only (can-make-catch (vessel-id (string-ascii 64)) (species (string-ascii 64)) (catch-weight uint))
    (match (map-get? vessel-quotas { vessel-id: vessel-id, species: species })
        quota-data (and
            (<= (+ (get used-quota quota-data) catch-weight) (get allocated-quota quota-data))
            (> (get quota-expiry quota-data) stacks-block-height)
        )
        false
    )
)

;; Get system-wide statistics
(define-read-only (get-system-stats)
    {
        total-registered-vessels: (var-get total-registered-vessels),
        total-active-vessels: (var-get total-active-vessels),
        total-quota-allocated: (var-get total-quota-allocated),
        contract-paused: (var-get contract-paused)
    }
)

;; Verify vessel license validity
(define-read-only (is-vessel-license-valid (vessel-id (string-ascii 64)))
    (match (map-get? vessels { vessel-id: vessel-id })
        vessel-data (and
            (get is-active vessel-data)
            (not (get is-suspended vessel-data))
            (> (get license-expiry vessel-data) stacks-block-height)
        )
        false
    )
)
