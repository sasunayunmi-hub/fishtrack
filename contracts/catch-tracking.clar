;; title: catch-tracking
;; version: 1.0.0
;; summary: Complete fish catch lifecycle tracking from sea to consumer
;; description: Smart contract for recording fish catches, processing stages, supply chain transfers, and consumer verification

;; =================================================================
;; CONSTANTS - Error codes and system parameters
;; =================================================================

(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_CATCH_NOT_FOUND (err u201))
(define-constant ERR_CATCH_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_VESSEL (err u203))
(define-constant ERR_INVALID_SPECIES (err u204))
(define-constant ERR_INVALID_WEIGHT (err u205))
(define-constant ERR_INVALID_LOCATION (err u206))
(define-constant ERR_PROCESSING_NOT_ALLOWED (err u207))
(define-constant ERR_INVALID_PROCESSOR (err u208))
(define-constant ERR_CATCH_ALREADY_PROCESSED (err u209))
(define-constant ERR_INVALID_STAGE (err u210))
(define-constant ERR_TRANSFER_NOT_ALLOWED (err u211))
(define-constant ERR_QUALITY_FAILED (err u212))

(define-constant MAX_CATCH_WEIGHT u50000000) ;; Maximum catch weight in grams (50 tons)
(define-constant MIN_CATCH_WEIGHT u100) ;; Minimum catch weight in grams (100g)
(define-constant MAX_PROCESSING_STAGES u10)
(define-constant CONTRACT_OWNER tx-sender)
(define-constant FISHERIES_REGISTRY_CONTRACT 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.fisheries-registry)

;; Processing stage constants
(define-constant STAGE_CAUGHT "caught")
(define-constant STAGE_PROCESSED "processed")
(define-constant STAGE_PACKAGED "packaged")
(define-constant STAGE_FROZEN "frozen")
(define-constant STAGE_SHIPPED "shipped")
(define-constant STAGE_DISTRIBUTED "distributed")
(define-constant STAGE_RETAIL "retail")
(define-constant STAGE_SOLD "sold")

;; Quality grades
(define-constant GRADE_PREMIUM "premium")
(define-constant GRADE_STANDARD "standard")
(define-constant GRADE_ECONOMY "economy")
(define-constant GRADE_REJECTED "rejected")

;; =================================================================
;; DATA VARIABLES - Global tracking metrics
;; =================================================================

(define-data-var total-catches uint u0)
(define-data-var total-processed-catches uint u0)
(define-data-var total-catch-weight uint u0)
(define-data-var total-processing-events uint u0)
(define-data-var contract-paused bool false)

;; =================================================================
;; DATA MAPS - Core catch and processing tracking
;; =================================================================

;; Individual catch records with complete metadata
(define-map catches
    { catch-id: (string-ascii 64) }
    {
        vessel-id: (string-ascii 64),
        fisher: principal,
        species: (string-ascii 64),
        catch-weight: uint,
        catch-location: (string-ascii 128),
        catch-timestamp: uint,
        current-stage: (string-ascii 32),
        quality-grade: (string-ascii 32),
        is-sustainable: bool,
        is-verified: bool,
        total-processing-events: uint,
        current-owner: principal,
        final-destination: (optional (string-ascii 128))
    }
)

;; Processing stage history for each catch
(define-map processing-stages
    { catch-id: (string-ascii 64), stage-id: uint }
    {
        stage-type: (string-ascii 32),
        processor: principal,
        processor-name: (string-ascii 128),
        processing-timestamp: uint,
        location: (string-ascii 128),
        temperature: (optional int),
        humidity: (optional uint),
        quality-notes: (string-ascii 256),
        next-stage-expected: uint
    }
)

;; Chain of custody transfers
(define-map custody-transfers
    { catch-id: (string-ascii 64), transfer-id: uint }
    {
        from-party: principal,
        to-party: principal,
        transfer-timestamp: uint,
        transfer-location: (string-ascii 128),
        transport-method: (string-ascii 64),
        estimated-arrival: uint,
        transfer-conditions: (string-ascii 256),
        is-verified: bool
    }
)

;; Quality assurance checkpoints
(define-map quality-checks
    { catch-id: (string-ascii 64), check-id: uint }
    {
        inspector: principal,
        inspection-timestamp: uint,
        quality-score: uint,
        temperature-check: int,
        freshness-score: uint,
        contamination-check: bool,
        certification-level: (string-ascii 64),
        notes: (string-ascii 256),
        passed: bool
    }
)

;; Species sustainability tracking
(define-map species-tracking
    { species: (string-ascii 64) }
    {
        total-caught: uint,
        total-weight: uint,
        sustainability-rating: (string-ascii 32),
        last-assessment: uint,
        quota-remaining: uint,
        seasonal-restrictions: bool
    }
)

;; Consumer verification codes
(define-map consumer-verification
    { verification-code: (string-ascii 32) }
    {
        catch-id: (string-ascii 64),
        generated-timestamp: uint,
        is-used: bool,
        consumer: (optional principal),
        verification-timestamp: (optional uint)
    }
)

;; =================================================================
;; PUBLIC FUNCTIONS - Core catch tracking operations
;; =================================================================

;; Record a new fish catch with complete metadata
(define-public (record-catch
    (catch-id (string-ascii 64))
    (vessel-id (string-ascii 64))
    (species (string-ascii 64))
    (catch-weight uint)
    (catch-location (string-ascii 128))
    (is-sustainable bool)
)
    (begin
        (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? catches { catch-id: catch-id })) ERR_CATCH_ALREADY_EXISTS)
        (asserts! (and (>= catch-weight MIN_CATCH_WEIGHT) (<= catch-weight MAX_CATCH_WEIGHT)) ERR_INVALID_WEIGHT)
        (asserts! (> (len species) u0) ERR_INVALID_SPECIES)
        (asserts! (> (len catch-location) u0) ERR_INVALID_LOCATION)
        
        ;; Verify vessel authorization (simplified for now - would integrate with fisheries registry)
        (asserts! (> (len vessel-id) u0) ERR_INVALID_VESSEL)
        ;; In production, this would call the fisheries registry contract
        ;; (asserts! (contract-call? .fisheries-registry get-vessel-info vessel-id) ERR_INVALID_VESSEL)
        ;; (asserts! (contract-call? .fisheries-registry is-authorized-operator vessel-id tx-sender) ERR_NOT_AUTHORIZED)
        ;; (asserts! (contract-call? .fisheries-registry can-make-catch vessel-id species catch-weight) ERR_NOT_AUTHORIZED)
        
        ;; Record the catch
        (map-set catches
            { catch-id: catch-id }
            {
                vessel-id: vessel-id,
                fisher: tx-sender,
                species: species,
                catch-weight: catch-weight,
                catch-location: catch-location,
                catch-timestamp: stacks-block-height,
                current-stage: STAGE_CAUGHT,
                quality-grade: GRADE_STANDARD,
                is-sustainable: is-sustainable,
                is-verified: false,
                total-processing-events: u0,
                current-owner: tx-sender,
                final-destination: none
            }
        )
        
        ;; Record initial processing stage
        (map-set processing-stages
            { catch-id: catch-id, stage-id: u0 }
            {
                stage-type: STAGE_CAUGHT,
                processor: tx-sender,
                processor-name: "Fishing Vessel",
                processing-timestamp: stacks-block-height,
                location: catch-location,
                temperature: none,
                humidity: none,
                quality-notes: "Fresh catch recorded on vessel",
                next-stage-expected: (+ stacks-block-height u144) ;; Expected processing within 24 hours
            }
        )
        
        ;; Update species tracking
        (let ((current-species-data (default-to 
                { total-caught: u0, total-weight: u0, sustainability-rating: "unknown", 
                  last-assessment: u0, quota-remaining: u0, seasonal-restrictions: false }
                (map-get? species-tracking { species: species }))))
            (map-set species-tracking
                { species: species }
                (merge current-species-data {
                    total-caught: (+ (get total-caught current-species-data) u1),
                    total-weight: (+ (get total-weight current-species-data) catch-weight),
                    last-assessment: stacks-block-height
                })
            )
        )
        
        ;; Update fisheries registry quota (would be integrated in production)
        ;; (try! (contract-call? .fisheries-registry update-quota-usage vessel-id species catch-weight))
        
        ;; Update global counters
        (var-set total-catches (+ (var-get total-catches) u1))
        (var-set total-catch-weight (+ (var-get total-catch-weight) catch-weight))
        
        (print {
            event: "catch-recorded",
            catch-id: catch-id,
            vessel-id: vessel-id,
            species: species,
            catch-weight: catch-weight,
            fisher: tx-sender,
            timestamp: stacks-block-height
        })
        
        (ok true)
    )
)

;; Update processing stage for a catch
(define-public (update-processing-stage
    (catch-id (string-ascii 64))
    (stage-type (string-ascii 32))
    (processor-name (string-ascii 128))
    (location (string-ascii 128))
    (temperature (optional int))
    (quality-notes (string-ascii 256))
)
    (let (
        (catch-data (unwrap! (map-get? catches { catch-id: catch-id }) ERR_CATCH_NOT_FOUND))
        (next-stage-id (+ (get total-processing-events catch-data) u1))
    )
        (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (or (is-eq tx-sender (get current-owner catch-data)) 
                     (is-eq tx-sender (get fisher catch-data))) ERR_NOT_AUTHORIZED)
        (asserts! (< (get total-processing-events catch-data) MAX_PROCESSING_STAGES) ERR_PROCESSING_NOT_ALLOWED)
        
        ;; Record the new processing stage
        (map-set processing-stages
            { catch-id: catch-id, stage-id: next-stage-id }
            {
                stage-type: stage-type,
                processor: tx-sender,
                processor-name: processor-name,
                processing-timestamp: stacks-block-height,
                location: location,
                temperature: temperature,
                humidity: none,
                quality-notes: quality-notes,
                next-stage-expected: (+ stacks-block-height u288) ;; Expected next stage within 48 hours
            }
        )
        
        ;; Update catch current stage
        (map-set catches
            { catch-id: catch-id }
            (merge catch-data {
                current-stage: stage-type,
                total-processing-events: next-stage-id,
                current-owner: tx-sender
            })
        )
        
        ;; Update global processing counter
        (var-set total-processing-events (+ (var-get total-processing-events) u1))
        (if (is-eq stage-type STAGE_PROCESSED)
            (var-set total-processed-catches (+ (var-get total-processed-catches) u1))
            true
        )
        
        (print {
            event: "stage-updated",
            catch-id: catch-id,
            stage-type: stage-type,
            processor: tx-sender,
            location: location,
            timestamp: stacks-block-height
        })
        
        (ok true)
    )
)

;; Transfer custody of a catch between parties
(define-public (transfer-custody
    (catch-id (string-ascii 64))
    (to-party principal)
    (transfer-location (string-ascii 128))
    (transport-method (string-ascii 64))
    (estimated-arrival uint)
    (transfer-conditions (string-ascii 256))
)
    (let (
        (catch-data (unwrap! (map-get? catches { catch-id: catch-id }) ERR_CATCH_NOT_FOUND))
        (transfer-id (get total-processing-events catch-data))
    )
        (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq tx-sender (get current-owner catch-data)) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq tx-sender to-party)) ERR_TRANSFER_NOT_ALLOWED)
        (asserts! (> estimated-arrival stacks-block-height) ERR_INVALID_STAGE)
        
        ;; Record custody transfer
        (map-set custody-transfers
            { catch-id: catch-id, transfer-id: transfer-id }
            {
                from-party: tx-sender,
                to-party: to-party,
                transfer-timestamp: stacks-block-height,
                transfer-location: transfer-location,
                transport-method: transport-method,
                estimated-arrival: estimated-arrival,
                transfer-conditions: transfer-conditions,
                is-verified: false
            }
        )
        
        ;; Update catch ownership
        (map-set catches
            { catch-id: catch-id }
            (merge catch-data { current-owner: to-party })
        )
        
        (print {
            event: "custody-transferred",
            catch-id: catch-id,
            from-party: tx-sender,
            to-party: to-party,
            transfer-location: transfer-location,
            timestamp: stacks-block-height
        })
        
        (ok true)
    )
)

;; Conduct quality assurance check
(define-public (conduct-quality-check
    (catch-id (string-ascii 64))
    (quality-score uint)
    (temperature-check int)
    (freshness-score uint)
    (contamination-check bool)
    (certification-level (string-ascii 64))
    (notes (string-ascii 256))
)
    (let (
        (catch-data (unwrap! (map-get? catches { catch-id: catch-id }) ERR_CATCH_NOT_FOUND))
        (check-id (get total-processing-events catch-data))
        (passed (and (>= quality-score u70) (>= freshness-score u80) (not contamination-check)))
    )
        (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (<= quality-score u100) ERR_INVALID_STAGE)
        (asserts! (<= freshness-score u100) ERR_INVALID_STAGE)
        
        ;; Record quality check
        (map-set quality-checks
            { catch-id: catch-id, check-id: check-id }
            {
                inspector: tx-sender,
                inspection-timestamp: stacks-block-height,
                quality-score: quality-score,
                temperature-check: temperature-check,
                freshness-score: freshness-score,
                contamination-check: contamination-check,
                certification-level: certification-level,
                notes: notes,
                passed: passed
            }
        )
        
        ;; Update catch quality grade based on scores
        (let ((new-grade (if passed
                            (if (>= quality-score u90) GRADE_PREMIUM GRADE_STANDARD)
                            GRADE_REJECTED)))
            (map-set catches
                { catch-id: catch-id }
                (merge catch-data {
                    quality-grade: new-grade,
                    is-verified: passed
                })
            )
        )
        
        (print {
            event: "quality-check-completed",
            catch-id: catch-id,
            inspector: tx-sender,
            quality-score: quality-score,
            passed: passed,
            timestamp: stacks-block-height
        })
        
        (ok passed)
    )
)

;; Generate consumer verification code
(define-public (generate-verification-code
    (catch-id (string-ascii 64))
    (verification-code (string-ascii 32))
)
    (let ((catch-data (unwrap! (map-get? catches { catch-id: catch-id }) ERR_CATCH_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get current-owner catch-data)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? consumer-verification { verification-code: verification-code })) ERR_CATCH_ALREADY_EXISTS)
        
        (map-set consumer-verification
            { verification-code: verification-code }
            {
                catch-id: catch-id,
                generated-timestamp: stacks-block-height,
                is-used: false,
                consumer: none,
                verification-timestamp: none
            }
        )
        
        (print {
            event: "verification-code-generated",
            catch-id: catch-id,
            verification-code: verification-code,
            timestamp: stacks-block-height
        })
        
        (ok true)
    )
)

;; =================================================================
;; READ-ONLY FUNCTIONS - Data retrieval and verification
;; =================================================================

;; Get complete catch information
(define-read-only (get-catch-info (catch-id (string-ascii 64)))
    (map-get? catches { catch-id: catch-id })
)

;; Get processing stage details
(define-read-only (get-processing-stage (catch-id (string-ascii 64)) (stage-id uint))
    (map-get? processing-stages { catch-id: catch-id, stage-id: stage-id })
)

;; Get custody transfer information
(define-read-only (get-custody-transfer (catch-id (string-ascii 64)) (transfer-id uint))
    (map-get? custody-transfers { catch-id: catch-id, transfer-id: transfer-id })
)

;; Get quality check results
(define-read-only (get-quality-check (catch-id (string-ascii 64)) (check-id uint))
    (map-get? quality-checks { catch-id: catch-id, check-id: check-id })
)

;; Verify consumer code and get catch details
(define-read-only (verify-consumer-code (verification-code (string-ascii 32)))
    (match (map-get? consumer-verification { verification-code: verification-code })
        verification-data (some {
            catch-id: (get catch-id verification-data),
            is-used: (get is-used verification-data),
            generated-timestamp: (get generated-timestamp verification-data)
        })
        none
    )
)

;; Get species sustainability information
(define-read-only (get-species-info (species (string-ascii 64)))
    (map-get? species-tracking { species: species })
)

;; Get system-wide tracking statistics
(define-read-only (get-tracking-stats)
    {
        total-catches: (var-get total-catches),
        total-processed-catches: (var-get total-processed-catches),
        total-catch-weight: (var-get total-catch-weight),
        total-processing-events: (var-get total-processing-events)
    }
)

;; Verify catch authenticity and traceability
(define-read-only (verify-catch-authenticity (catch-id (string-ascii 64)))
    (match (map-get? catches { catch-id: catch-id })
        catch-data (some {
            vessel-id: (get vessel-id catch-data),
            species: (get species catch-data),
            catch-location: (get catch-location catch-data),
            is-sustainable: (get is-sustainable catch-data),
            is-verified: (get is-verified catch-data),
            quality-grade: (get quality-grade catch-data),
            current-stage: (get current-stage catch-data)
        })
        none
    )
)
