;; Stx Zenith Academic Repository Protocol - Decentralized Research Publication System

;; Administrative Configuration and Error Response Codes
(define-constant PROTOCOL_OVERSEER tx-sender)
(define-constant ERR_FORBIDDEN_OPERATION (err u300))
(define-constant ERR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_PUBLICATION (err u302))
(define-constant ERR_INVALID_TITLE_FORMAT (err u303))
(define-constant ERR_INVALID_CONTENT_SIZE (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))

;; Sequential Identifier Management System
(define-data-var manuscript-counter uint u0)

;; Core Repository Data Structures and Access Control Maps

;; Publication registry containing all manuscript metadata
(define-map manuscript-repository
  { manuscript-identifier: uint }
  {
    manuscript-header: (string-ascii 80),
    manuscript-contributor: principal,
    content-byte-size: uint,
    publication-timestamp: uint,
    research-summary: (string-ascii 256),
    topic-tags: (list 8 (string-ascii 40))
  }
)

;; Access permission tracking for manuscript visibility
(define-map visibility-permissions
  { manuscript-identifier: uint, academic-user: principal }
  { read-authorized: bool }
)

;; Manuscript Existence and Ownership Verification Functions

;; Determines if a manuscript exists within the repository system
(define-private (manuscript-registered (manuscript-id uint))
  (is-some (map-get? manuscript-repository { manuscript-identifier: manuscript-id }))
)

;; Validates manuscript ownership by comparing contributor addresses
(define-private (verify-manuscript-ownership (manuscript-id uint) (contributor principal))
  (match (map-get? manuscript-repository { manuscript-identifier: manuscript-id })
    manuscript-record (is-eq (get manuscript-contributor manuscript-record) contributor)
    false
  )
)

;; Retrieves manuscript content size for storage calculations
(define-private (fetch-manuscript-size (manuscript-id uint))
  (default-to u0 
    (get content-byte-size 
      (map-get? manuscript-repository { manuscript-identifier: manuscript-id })
    )
  )
)

;; Tag Validation and Processing Functions

;; Validates individual topic tag format and length constraints
(define-private (validate-single-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

;; Comprehensive tag list validation including count and format verification
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 40))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u8)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Primary Manuscript Registration and Publication Functions

;; Alternative manuscript cataloging function with enhanced validation
(define-public (archive-research-manuscript (header (string-ascii 80)) (byte-size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (new-manuscript-id (+ (var-get manuscript-counter) u1))
    )
    ;; Comprehensive input parameter validation suite
    (asserts! (> (len header) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len header) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> byte-size u0) ERR_INVALID_CONTENT_SIZE)
    (asserts! (< byte-size u2000000000) ERR_INVALID_CONTENT_SIZE)
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Insert manuscript record into repository storage
    (map-insert manuscript-repository
      { manuscript-identifier: new-manuscript-id }
      {
        manuscript-header: header,
        manuscript-contributor: tx-sender,
        content-byte-size: byte-size,
        publication-timestamp: block-height,
        research-summary: summary,
        topic-tags: tags
      }
    )

    ;; Establish initial visibility permissions for manuscript contributor
    (map-insert visibility-permissions
      { manuscript-identifier: new-manuscript-id, academic-user: tx-sender }
      { read-authorized: true }
    )

    ;; Increment global manuscript counter for next publication
    (var-set manuscript-counter new-manuscript-id)
    (ok new-manuscript-id)
  )
)

;; Enhanced manuscript submission function with detailed validation
(define-public (submit-academic-publication (header (string-ascii 80)) (byte-size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (publication-id (+ (var-get manuscript-counter) u1))
    )
    ;; Sequential validation of all manuscript parameters
    (asserts! (> (len header) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len header) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> byte-size u0) ERR_INVALID_CONTENT_SIZE)
    (asserts! (< byte-size u2000000000) ERR_INVALID_CONTENT_SIZE)
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Store manuscript metadata in permanent repository
    (map-insert manuscript-repository
      { manuscript-identifier: publication-id }
      {
        manuscript-header: header,
        manuscript-contributor: tx-sender,
        content-byte-size: byte-size,
        publication-timestamp: block-height,
        research-summary: summary,
        topic-tags: tags
      }
    )

    ;; Configure default access permissions for manuscript contributor
    (map-insert visibility-permissions
      { manuscript-identifier: publication-id, academic-user: tx-sender }
      { read-authorized: true }
    )

    ;; Update sequential manuscript identifier counter
    (var-set manuscript-counter publication-id)
    (ok publication-id)
  )
)

;; Manuscript Metadata Management and Update Functions

;; Comprehensive manuscript metadata revision function
(define-public (revise-manuscript-details (manuscript-id uint) (updated-header (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (current-record (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Verify manuscript exists in repository system
    (asserts! (manuscript-registered manuscript-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Confirm transaction sender is original manuscript contributor
    (asserts! (is-eq (get manuscript-contributor current-record) tx-sender) ERR_PERMISSION_DENIED)

    ;; Validate all updated manuscript parameters
    (asserts! (> (len updated-header) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-header) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> updated-size u0) ERR_INVALID_CONTENT_SIZE)
    (asserts! (< updated-size u2000000000) ERR_INVALID_CONTENT_SIZE)
    (asserts! (> (len updated-summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_TITLE_FORMAT)

    ;; Update manuscript record while preserving immutable contributor and timestamp data
    (map-set manuscript-repository
      { manuscript-identifier: manuscript-id }
      (merge current-record { 
        manuscript-header: updated-header, 
        content-byte-size: updated-size, 
        research-summary: updated-summary, 
        topic-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Manuscript Removal and Archive Management Functions

;; Permanent manuscript removal from repository system
(define-public (remove-manuscript-from-archive (manuscript-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Validate manuscript existence in repository
    (asserts! (manuscript-registered manuscript-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Verify removal authorization by original contributor
    (asserts! (is-eq (get manuscript-contributor manuscript-record) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute permanent manuscript deletion from repository storage
    (map-delete manuscript-repository { manuscript-identifier: manuscript-id })
    (ok true)
  )
)

;; User Interface Data Retrieval and Display Functions

;; Constructs formatted manuscript display data for frontend interfaces
(define-public (generate-manuscript-display (manuscript-id uint))
  (let
    (
      (manuscript-data (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Assemble user interface display structure
    (ok {
      interface-title: "Academic Manuscript Details",
      manuscript-header: (get manuscript-header manuscript-data),
      manuscript-contributor: (get manuscript-contributor manuscript-data),
      research-summary: (get research-summary manuscript-data),
      topic-tags: (get topic-tags manuscript-data)
    })
  )
)

;; Generates comprehensive manuscript view for detailed inspection
(define-public (construct-detailed-view (manuscript-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Build complete manuscript presentation structure
    (ok {
      title: (get manuscript-header manuscript-record),
      author: (get manuscript-contributor manuscript-record),
      size: (get content-byte-size manuscript-record),
      abstract: (get research-summary manuscript-record),
      keywords: (get topic-tags manuscript-record)
    })
  )
)

;; Optimized Data Retrieval Functions for Performance Enhancement

;; Lightweight manuscript information retrieval for basic operations
(define-public (fetch-manuscript-essentials (manuscript-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return core manuscript identification data
    (ok {
      manuscript-header: (get manuscript-header manuscript-record),
      manuscript-contributor: (get manuscript-contributor manuscript-record),
      content-byte-size: (get content-byte-size manuscript-record)
    })
  )
)

;; Ultra-minimal manuscript data retrieval for maximum computational efficiency
(define-public (retrieve-core-identifiers (manuscript-id uint))
  (let
    (
      (manuscript-data (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Provide only essential identification parameters
    (ok {
      manuscript-header: (get manuscript-header manuscript-data),
      manuscript-contributor: (get manuscript-contributor manuscript-data)
    })
  )
)

;; Specialized manuscript abstract retrieval for preview functionality
(define-public (extract-manuscript-abstract (manuscript-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? manuscript-repository { manuscript-identifier: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get research-summary manuscript-record))
  )
)

;; Manuscript Validation and Quality Assurance Functions

;; Comprehensive manuscript submission validation suite
(define-public (validate-submission-parameters (header (string-ascii 80)) (byte-size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Sequential validation of manuscript header parameters
    (asserts! (> (len header) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len header) u81) ERR_INVALID_TITLE_FORMAT)

    ;; Content size boundary validation for storage optimization
    (asserts! (> byte-size u0) ERR_INVALID_CONTENT_SIZE)
    (asserts! (< byte-size u2000000000) ERR_INVALID_CONTENT_SIZE)

    ;; Research summary length constraint verification
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)

    ;; Topic tag collection format and constraint validation
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; All parameter validation checks successfully completed
    (ok true)
  )
)

