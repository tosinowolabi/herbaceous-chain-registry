;; Herbaceous-Specimen-Chain-Registry
;; Ensures scientific data integrity through blockchain-based specimen provenance

;; ===============================
;; SYSTEM CONFIGURATION CONSTANTS
;; ===============================

;; Administrative control parameters
(define-constant CONTRACT_ADMINISTRATOR tx-sender)
(define-constant ERROR_UNAUTHORIZED_ACCESS (err u700))
(define-constant ERROR_INVALID_SPECIMEN_ENTRY (err u701))
(define-constant ERROR_DUPLICATE_REGISTRATION (err u702))
(define-constant ERROR_NAMING_CONVENTION_BREACH (err u703))
(define-constant ERROR_MEASUREMENT_OUT_OF_BOUNDS (err u704))
(define-constant ERROR_INSUFFICIENT_PRIVILEGES (err u705))

;; ===============================
;; DATA STORAGE ARCHITECTURE
;; ===============================

;; Core specimen registration database
(define-map botanical-specimen-registry
  { specimen-record-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-guardian: principal,
    biometric-measurement: uint,
    registration-timestamp: uint,
    scientific-description: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map specimen-access-permissions
  { specimen-record-id: uint, research-participant: principal }
  { data-access-granted: bool }
)

;; Sequential identifier tracking mechanism
(define-data-var next-available-id uint u0)

;; ===============================
;; INTERNAL VALIDATION MECHANISMS
;; ===============================

;; Verifies specimen record presence in registry
(define-private (specimen-record-present (record-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-record-id: record-id }))
)

;; Validates genetic marker formatting compliance
(define-private (genetic-markers-conform-standards (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-individual-marker marker-list)) (len marker-list))
  )
)

;; Confirms specimen ownership authorization
(define-private (verify-specimen-ownership (record-id uint) (claimant principal))
  (match (map-get? botanical-specimen-registry { specimen-record-id: record-id })
    specimen-info (is-eq (get specimen-guardian specimen-info) claimant)
    false
  )
)

;; Retrieves biometric data from specimen record
(define-private (get-specimen-biometrics (record-id uint))
  (default-to u0 
    (get biometric-measurement 
      (map-get? botanical-specimen-registry { specimen-record-id: record-id })
    )
  )
)

;; Validates individual genetic marker format
(define-private (validate-individual-marker (genetic-marker (string-ascii 40)))
  (and 
    (> (len genetic-marker) u0)
    (< (len genetic-marker) u41)
  )
)

;; ===============================
;; PRIMARY SPECIMEN OPERATIONS
;; ===============================

;; Creates comprehensive specimen visualization output
(define-public (create-specimen-display (record-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    (ok {
      display-category: "Botanical Specimen Information Panel",
      scientific-designation: (get scientific-designation specimen-info),
      specimen-guardian: (get specimen-guardian specimen-info),
      scientific-description: (get scientific-description specimen-info),
      genetic-identifiers: (get genetic-identifiers specimen-info)
    })
  )
)

;; Registers new botanical specimen with complete metadata
(define-public (register-botanical-specimen (species-name (string-ascii 80)) (measurement-value uint) (description-text (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-record-id (+ (var-get next-available-id) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (> (len species-name) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len species-name) u81) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (> measurement-value u0) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (< measurement-value u2000000000) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (> (len description-text) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len description-text) u257) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (genetic-markers-conform-standards genetic-markers) ERROR_NAMING_CONVENTION_BREACH)

    ;; Insert specimen data into blockchain registry
    (map-insert botanical-specimen-registry
      { specimen-record-id: new-record-id }
      {
        scientific-designation: species-name,
        specimen-guardian: tx-sender,
        biometric-measurement: measurement-value,
        registration-timestamp: block-height,
        scientific-description: description-text,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Initialize specimen access control
    (map-insert specimen-access-permissions
      { specimen-record-id: new-record-id, research-participant: tx-sender }
      { data-access-granted: true }
    )

    ;; Update sequential counter
    (var-set next-available-id new-record-id)
    (ok new-record-id)
  )
)

;; Alternative specimen registration implementation
(define-public (catalog-plant-specimen (taxonomic-name (string-ascii 80)) (physical-measurement uint) (notes (string-ascii 256)) (dna-markers (list 8 (string-ascii 40))))
  (let
    (
      (assigned-id (+ (var-get next-available-id) u1))
    )
    ;; Scientific naming validation procedures
    (asserts! (> (len taxonomic-name) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len taxonomic-name) u81) ERROR_NAMING_CONVENTION_BREACH)
    ;; Physical measurement boundary checks
    (asserts! (> physical-measurement u0) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (< physical-measurement u2000000000) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    ;; Scientific notation validation
    (asserts! (> (len notes) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len notes) u257) ERROR_NAMING_CONVENTION_BREACH)
    ;; DNA marker standard compliance
    (asserts! (genetic-markers-conform-standards dna-markers) ERROR_NAMING_CONVENTION_BREACH)

    ;; Permanent specimen record creation
    (map-insert botanical-specimen-registry
      { specimen-record-id: assigned-id }
      {
        scientific-designation: taxonomic-name,
        specimen-guardian: tx-sender,
        biometric-measurement: physical-measurement,
        registration-timestamp: block-height,
        scientific-description: notes,
        genetic-identifiers: dna-markers
      }
    )

    ;; Establish initial access permissions
    (map-insert specimen-access-permissions
      { specimen-record-id: assigned-id, research-participant: tx-sender }
      { data-access-granted: true }
    )

    ;; Increment identification sequence
    (var-set next-available-id assigned-id)
    (ok assigned-id)
  )
)

;; ===============================
;; SPECIMEN MODIFICATION FUNCTIONS
;; ===============================

;; Updates existing specimen record with revised information
(define-public (modify-specimen-data (record-id uint) (updated-name (string-ascii 80)) (updated-measurement uint) (updated-description (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-data (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Verify record existence and ownership permissions
    (asserts! (specimen-record-present record-id) ERROR_INVALID_SPECIMEN_ENTRY)
    (asserts! (is-eq (get specimen-guardian current-data) tx-sender) ERROR_INSUFFICIENT_PRIVILEGES)

    ;; Validate all updated specimen information
    (asserts! (> (len updated-name) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len updated-name) u81) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (> updated-measurement u0) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (< updated-measurement u2000000000) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (> (len updated-description) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len updated-description) u257) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (genetic-markers-conform-standards updated-markers) ERROR_NAMING_CONVENTION_BREACH)

    ;; Apply specimen record modifications
    (map-set botanical-specimen-registry
      { specimen-record-id: record-id }
      (merge current-data { 
        scientific-designation: updated-name, 
        biometric-measurement: updated-measurement, 
        scientific-description: updated-description, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical registry
(define-public (remove-specimen-record (record-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Verify record existence and deletion authorization
    (asserts! (specimen-record-present record-id) ERROR_INVALID_SPECIMEN_ENTRY)
    (asserts! (is-eq (get specimen-guardian specimen-data) tx-sender) ERROR_INSUFFICIENT_PRIVILEGES)

    ;; Execute permanent record removal
    (map-delete botanical-specimen-registry { specimen-record-id: record-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL OPTIMIZATIONS
;; ===============================

;; Retrieves core specimen information with minimal gas usage
(define-public (fetch-specimen-essentials (record-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Return essential specimen identification data
    (ok {
      scientific-designation: (get scientific-designation specimen-data),
      specimen-guardian: (get specimen-guardian specimen-data),
      biometric-measurement: (get biometric-measurement specimen-data)
    })
  )
)

;; Constructs detailed specimen visualization package
(define-public (build-specimen-profile (record-id uint))
  (let
    (
      (complete-data (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Assemble comprehensive specimen profile
    (ok {
      designation: (get scientific-designation complete-data),
      guardian: (get specimen-guardian complete-data),
      measurement: (get biometric-measurement complete-data),
      description: (get scientific-description complete-data),
      markers: (get genetic-identifiers complete-data)
    })
  )
)

;; Optimized minimal specimen data retrieval
(define-public (get-specimen-basics (record-id uint))
  (let
    (
      (basic-info (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Return citation-ready minimal information
    (ok {
      scientific-designation: (get scientific-designation basic-info),
      specimen-guardian: (get specimen-guardian basic-info)
    })
  )
)

;; ===============================
;; SPECIALIZED QUERY FUNCTIONS
;; ===============================

;; Extracts scientific description field exclusively
(define-public (retrieve-specimen-description (record-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    (ok (get scientific-description specimen-record))
  )
)

;; Validates specimen registration parameters before submission
(define-public (verify-registration-parameters (name (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature compliance verification
    (asserts! (> (len name) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len name) u81) ERROR_NAMING_CONVENTION_BREACH)
    ;; Biometric measurement range validation
    (asserts! (> measurement u0) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    (asserts! (< measurement u2000000000) ERROR_MEASUREMENT_OUT_OF_BOUNDS)
    ;; Scientific description format compliance
    (asserts! (> (len description) u0) ERROR_NAMING_CONVENTION_BREACH)
    (asserts! (< (len description) u257) ERROR_NAMING_CONVENTION_BREACH)
    ;; Genetic marker standard adherence
    (asserts! (genetic-markers-conform-standards markers) ERROR_NAMING_CONVENTION_BREACH)
    (ok true)
  )
)

;; Generates specimen record summary for research applications
(define-public (produce-research-summary (record-id uint))
  (let
    (
      (research-data (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Create research-oriented data summary
    (ok {
      research-subject: (get scientific-designation research-data),
      data-custodian: (get specimen-guardian research-data),
      quantitative-data: (get biometric-measurement research-data),
      collection-height: (get registration-timestamp research-data),
      taxonomic-notes: (get scientific-description research-data),
      molecular-signatures: (get genetic-identifiers research-data)
    })
  )
)

;; Validates specimen record integrity and completeness
(define-public (audit-specimen-record (record-id uint))
  (let
    (
      (audit-target (unwrap! (map-get? botanical-specimen-registry { specimen-record-id: record-id }) ERROR_INVALID_SPECIMEN_ENTRY))
    )
    ;; Comprehensive record integrity assessment
    (ok {
      record-exists: true,
      naming-valid: (and (> (len (get scientific-designation audit-target)) u0) (< (len (get scientific-designation audit-target)) u81)),
      measurement-valid: (and (> (get biometric-measurement audit-target) u0) (< (get biometric-measurement audit-target) u2000000000)),
      description-valid: (and (> (len (get scientific-description audit-target)) u0) (< (len (get scientific-description audit-target)) u257)),
      markers-valid: (genetic-markers-conform-standards (get genetic-identifiers audit-target))
    })
  )
)

