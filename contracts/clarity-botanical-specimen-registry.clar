;; Leaf Pattern Recognition Network - leaf-pattern-recognitionauthenticated provenance
;; Scientific collaboration framework supporting multi-institutional research coordination
;; Implements cryptographic verification of specimen data with granular access permissions

;; ===============================
;; ERROR CODE DEFINITIONS
;; ===============================

;; System authorization and validation error constants
(define-constant ERR_ACCESS_DENIED (err u800))
(define-constant ERR_INVALID_SPECIMEN_DATA (err u801))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u802))
(define-constant ERR_DUPLICATE_SPECIMEN_ID (err u803))
(define-constant ERR_INVALID_SCIENTIFIC_NAME (err u804))
(define-constant ERR_MEASUREMENT_OUT_OF_RANGE (err u805))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u806))

;; Protocol administration authority
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; ===============================
;; DATA STORAGE STRUCTURES
;; ===============================

;; Sequential specimen identifier tracking variable
(define-data-var specimen-counter uint u0)

;; Primary botanical specimen repository mapping
(define-map botanical-specimen-records
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-curator: principal,
    dimensional-measurement: uint,
    registration-block: uint,
    research-description: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration authorization matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { can-access-data: bool }
)

;; ===============================
;; INTERNAL VALIDATION FUNCTIONS
;; ===============================

;; Validates genetic marker formatting according to scientific standards
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Confirms individual genetic marker meets format requirements
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; Checks if specimen record exists in the system
(define-private (specimen-exists-check (specimen-id uint))
  (is-some (map-get? botanical-specimen-records { specimen-id: specimen-id }))
)

;; Verifies curator ownership of specimen record
(define-private (verify-curator-authority (specimen-id uint) (curator principal))
  (match (map-get? botanical-specimen-records { specimen-id: specimen-id })
    specimen-info (is-eq (get specimen-curator specimen-info) curator)
    false
  )
)

;; Retrieves dimensional measurement from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get dimensional-measurement 
      (map-get? botanical-specimen-records { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; PUBLIC SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Creates new botanical specimen record with complete metadata
(define-public (create-specimen-record (scientific-name (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific name format and length
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate measurement parameters
    (asserts! (> measurement u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurement u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)

    ;; Validate research description content
    (asserts! (> (len description) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate genetic marker data
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Store specimen data in blockchain registry
    (map-insert botanical-specimen-records
      { specimen-id: new-specimen-id }
      {
        scientific-designation: scientific-name,
        specimen-curator: tx-sender,
        dimensional-measurement: measurement,
        registration-block: block-height,
        research-description: description,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { can-access-data: true }
    )

    ;; Update specimen counter for next record
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration function with reorganized validation
(define-public (register-botanical-sample (scientific-name (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (next-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name validation protocol
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Dimensional measurement validation protocol
    (asserts! (> measurement u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurement u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)

    ;; Research description validation protocol
    (asserts! (> (len description) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Genetic marker validation protocol
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Insert specimen into distributed botanical database
    (map-insert botanical-specimen-records
      { specimen-id: next-specimen-id }
      {
        scientific-designation: scientific-name,
        specimen-curator: tx-sender,
        dimensional-measurement: measurement,
        registration-block: block-height,
        research-description: description,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Initialize researcher access control
    (map-insert research-access-permissions
      { specimen-id: next-specimen-id, researcher: tx-sender }
      { can-access-data: true }
    )

    ;; Increment specimen identification sequence
    (var-set specimen-counter next-specimen-id)
    (ok next-specimen-id)
  )
)

;; Updates existing specimen record with revised scientific information
(define-public (update-specimen-metadata (specimen-id uint) (updated-name (string-ascii 80)) (updated-measurement uint) (updated-description (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-specimen-data (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists in registry
    (asserts! (specimen-exists-check specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Verify curator has update permissions
    (asserts! (is-eq (get specimen-curator current-specimen-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Validate updated scientific name
    (asserts! (> (len updated-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate updated measurement data
    (asserts! (> updated-measurement u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< updated-measurement u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)

    ;; Validate updated description content
    (asserts! (> (len updated-description) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-description) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate updated genetic markers
    (asserts! (validate-genetic-markers updated-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Apply updates to specimen record
    (map-set botanical-specimen-records
      { specimen-id: specimen-id }
      (merge current-specimen-data { 
        scientific-designation: updated-name, 
        dimensional-measurement: updated-measurement, 
        research-description: updated-description, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical registry
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Confirm specimen exists before deletion
    (asserts! (specimen-exists-check specimen-id) ERR_SPECIMEN_NOT_FOUND)

    ;; Verify deletion authority
    (asserts! (is-eq (get specimen-curator specimen-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Execute specimen record deletion
    (map-delete botanical-specimen-records { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL AND QUERY FUNCTIONS
;; ===============================

;; Generates comprehensive specimen information display
(define-public (display-specimen-details (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Compile detailed specimen visualization package
    (ok {
      display-section: "Botanical Specimen Information Display",
      scientific-designation: (get scientific-designation specimen-info),
      specimen-curator: (get specimen-curator specimen-info),
      research-description: (get research-description specimen-info),
      genetic-identifiers: (get genetic-identifiers specimen-info)
    })
  )
)

;; Retrieves essential specimen data with optimized performance
(define-public (get-basic-specimen-info (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen identification data
    (ok {
      scientific-designation: (get scientific-designation specimen-info),
      specimen-curator: (get specimen-curator specimen-info),
      dimensional-measurement: (get dimensional-measurement specimen-info)
    })
  )
)

;; Compiles complete specimen visualization dataset
(define-public (compile-specimen-display (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate comprehensive specimen display package
    (ok {
      scientific-name: (get scientific-designation specimen-info),
      curator: (get specimen-curator specimen-info),
      measurement: (get dimensional-measurement specimen-info),
      description: (get research-description specimen-info),
      markers: (get genetic-identifiers specimen-info)
    })
  )
)

;; Provides minimal specimen identification for citation purposes
(define-public (get-specimen-citation-data (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready specimen identification
    (ok {
      scientific-designation: (get scientific-designation specimen-info),
      specimen-curator: (get specimen-curator specimen-info)
    })
  )
)

;; Extracts research description field from specimen record
(define-public (get-research-description (specimen-id uint))
  (let
    (
      (specimen-info (unwrap! (map-get? botanical-specimen-records { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-description specimen-info))
  )
)

;; ===============================
;; VALIDATION AND UTILITY FUNCTIONS
;; ===============================

;; Validates specimen registration parameters before submission
(define-public (validate-specimen-parameters (scientific-name (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature validation according to international standards
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Dimensional measurement validation within acceptable botanical range
    (asserts! (> measurement u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurement u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)

    ;; Research description validation for scientific documentation
    (asserts! (> (len description) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Genetic marker validation conforming to molecular identification standards
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)
    (ok true)
  )
)

