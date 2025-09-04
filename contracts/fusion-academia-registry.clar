;; fusion-academia-registry
;; Designed for decentralized scholarly content management on blockchain infrastructure

;; System-wide Error Constants
(define-constant VAULT_OWNER tx-sender)
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_TITLE_VALIDATION_FAILED (err u303))
(define-constant ERR_SIZE_VALIDATION_FAILED (err u304))
(define-constant ERR_USER_NOT_AUTHORIZED (err u300))
(define-constant ERR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERR_MANUSCRIPT_ALREADY_EXISTS (err u302))

;; Global Manuscript Counter
(define-data-var manuscript-counter uint u0)

;; Core Data Storage Maps
(define-map manuscript-vault
  { manuscript-id: uint }
  {
    document-title: (string-ascii 80),
    document-creator: principal,
    document-size: uint,
    creation-height: uint,
    document-summary: (string-ascii 256),
    tag-collection: (list 8 (string-ascii 40))
  }
)

(define-map permission-matrix
  { manuscript-id: uint, user-principal: principal }
  { access-granted: bool }
)

;; Utility Functions for Data Validation
(define-private (manuscript-exists (manuscript-id uint))
  (is-some (map-get? manuscript-vault { manuscript-id: manuscript-id }))
)

(define-private (validate-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

(define-private (validate-tag-collection (tags (list 8 (string-ascii 40))))
  (and
    (> (len tags) u0)
    (<= (len tags) u8)
    (is-eq (len (filter validate-tag tags)) (len tags))
  )
)

(define-private (verify-document-owner (manuscript-id uint) (user principal))
  (match (map-get? manuscript-vault { manuscript-id: manuscript-id })
    document-info (is-eq (get document-creator document-info) user)
    false
  )
)

(define-private (fetch-document-size (manuscript-id uint))
  (default-to u0 
    (get document-size 
      (map-get? manuscript-vault { manuscript-id: manuscript-id })
    )
  )
)

;; Primary Document Storage Function
(define-public (store-new-manuscript (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (new-manuscript-id (+ (var-get manuscript-counter) u1))
    )
    ;; Comprehensive input validation
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> size u0) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (< size u2000000000) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (validate-tag-collection tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Insert manuscript data into vault
    (map-insert manuscript-vault
      { manuscript-id: new-manuscript-id }
      {
        document-title: title,
        document-creator: tx-sender,
        document-size: size,
        creation-height: block-height,
        document-summary: summary,
        tag-collection: tags
      }
    )

    ;; Establish creator access permissions
    (map-insert permission-matrix
      { manuscript-id: new-manuscript-id, user-principal: tx-sender }
      { access-granted: true }
    )

    ;; Increment global counter
    (var-set manuscript-counter new-manuscript-id)
    (ok new-manuscript-id)
  )
)

;; Alternative Document Registration Implementation
(define-public (archive-research-document (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (document-id (+ (var-get manuscript-counter) u1))
    )
    ;; Validation checkpoint system
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> size u0) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (< size u2000000000) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (validate-tag-collection tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Commit document to archive
    (map-insert manuscript-vault
      { manuscript-id: document-id }
      {
        document-title: title,
        document-creator: tx-sender,
        document-size: size,
        creation-height: block-height,
        document-summary: summary,
        tag-collection: tags
      }
    )

    ;; Initialize access control
    (map-insert permission-matrix
      { manuscript-id: document-id, user-principal: tx-sender }
      { access-granted: true }
    )

    ;; Update sequence tracker
    (var-set manuscript-counter document-id)
    (ok document-id)
  )
)

;; Document Metadata Modification Function
(define-public (modify-document-details (manuscript-id uint) (new-title (string-ascii 80)) (new-size uint) (new-summary (string-ascii 256)) (new-tags (list 8 (string-ascii 40))))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Existence verification
    (asserts! (manuscript-exists manuscript-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Authorization verification
    (asserts! (is-eq (get document-creator document-info) tx-sender) ERR_PERMISSION_DENIED)

    ;; New data validation suite
    (asserts! (> (len new-title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len new-title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> new-size u0) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (< new-size u2000000000) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (> (len new-summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len new-summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (validate-tag-collection new-tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Execute metadata update with preserved immutable fields
    (map-set manuscript-vault
      { manuscript-id: manuscript-id }
      (merge document-info { 
        document-title: new-title, 
        document-size: new-size, 
        document-summary: new-summary, 
        tag-collection: new-tags 
      })
    )
    (ok true)
  )
)

;; Document Removal Function - Eliminates manuscript from vault
(define-public (remove-manuscript-from-vault (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Document existence check
    (asserts! (manuscript-exists manuscript-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Owner authorization check
    (asserts! (is-eq (get document-creator document-info) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute document deletion
    (map-delete manuscript-vault { manuscript-id: manuscript-id })
    (ok true)
  )
)

;; Interface Generation and Display Functions

;; Creates structured display data for user interface
(define-public (build-document-display (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Assemble display structure
    (ok {
      page-title: "Manuscript Vault Document Details",
      document-title: (get document-title document-info),
      document-creator: (get document-creator document-info),
      document-summary: (get document-summary document-info),
      tag-collection: (get tag-collection document-info)
    })
  )
)

;; Generates comprehensive document view for interface rendering
(define-public (construct-document-view (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Build complete view structure
    (ok {
      title: (get document-title document-info),
      creator: (get document-creator document-info),
      size: (get document-size document-info),
      summary: (get document-summary document-info),
      tags: (get tag-collection document-info)
    })
  )
)

;; Efficient Data Retrieval Functions

;; Streamlined document information access
(define-public (fetch-document-essentials (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return core document data
    (ok {
      document-title: (get document-title document-info),
      document-creator: (get document-creator document-info),
      document-size: (get document-size document-info)
    })
  )
)
;; Optimized function for minimal data transfer requirements

;; High-performance document identification retrieval
(define-public (get-document-identity (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return identification essentials for maximum performance
    (ok {
      document-title: (get document-title document-info),
      document-creator: (get document-creator document-info)
    })
  )
)
;; Performance-optimized function returning core identification only

;; Dedicated summary extraction function
(define-public (extract-document-summary (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get document-summary document-info))
  )
)

;; Document Submission Validation Framework
(define-public (validate-document-submission (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title validation checkpoint
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)

    ;; Size validation checkpoint
    (asserts! (> size u0) ERR_SIZE_VALIDATION_FAILED)
    (asserts! (< size u2000000000) ERR_SIZE_VALIDATION_FAILED)

    ;; Summary validation checkpoint
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)

    ;; Tag collection validation checkpoint
    (asserts! (validate-tag-collection tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Validation framework completed successfully
    (ok true)
  )
)

;; Additional utility functions for enhanced functionality

;; Document counter retrieval for system monitoring
(define-public (get-total-manuscripts)
  (ok (var-get manuscript-counter))
)

;; Verification function for manuscript ownership
(define-public (verify-manuscript-ownership (manuscript-id uint) (user principal))
  (match (map-get? manuscript-vault { manuscript-id: manuscript-id })
    document-info (ok (is-eq (get document-creator document-info) user))
    ERR_MANUSCRIPT_NOT_FOUND
  )
)

;; Tag collection extraction utility
(define-public (retrieve-document-tags (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get tag-collection document-info))
  )
)

;; Document creation timestamp retrieval
(define-public (get-manuscript-timestamp (manuscript-id uint))
  (let
    (
      (document-info (unwrap! (map-get? manuscript-vault { manuscript-id: manuscript-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get creation-height document-info))
  )
)

