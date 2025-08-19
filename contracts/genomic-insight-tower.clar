;; genomic-insight-tower - Decentralized Academic Publishing System

;; System Error Constants
(define-constant ERR_DUPLICATE_SUBMISSION (err u302))
(define-constant ERR_INVALID_TITLE_FORMAT (err u303))
(define-constant ERR_INVALID_DOCUMENT_SIZE (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_FORBIDDEN_ACTION (err u300))
(define-constant ERR_DOCUMENT_NOT_FOUND (err u301))


;; Contract Owner Configuration
(define-constant SYSTEM_OWNER tx-sender)

;; Global Document Counter
(define-data-var manuscript-counter uint u0)

;; Document Repository Storage
(define-map manuscript-repository
  { document-id: uint }
  {
    document-title: (string-ascii 80),
    document-creator: principal,
    document-size: uint,
    creation-block: uint,
    document-summary: (string-ascii 256),
    document-tags: (list 8 (string-ascii 40))
  }
)

;; Access Control Matrix
(define-map permission-matrix
  { document-id: uint, user: principal }
  { has-access: bool }
)

;; Document Tag Validation Helper
(define-private (validate-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

;; Comprehensive Tag List Validation
(define-private (validate-tag-collection (tags (list 8 (string-ascii 40))))
  (and
    (> (len tags) u0)
    (<= (len tags) u8)
    (is-eq (len (filter validate-tag tags)) (len tags))
  )
)

;; Document Existence Verification
(define-private (document-exists (doc-id uint))
  (is-some (map-get? manuscript-repository { document-id: doc-id }))
)

;; Creator Authorization Check
(define-private (verify-creator (doc-id uint) (requester principal))
  (match (map-get? manuscript-repository { document-id: doc-id })
    document-info (is-eq (get document-creator document-info) requester)
    false
  )
)

;; Document Size Retrieval
(define-private (fetch-document-size (doc-id uint))
  (default-to u0 
    (get document-size 
      (map-get? manuscript-repository { document-id: doc-id })
    )
  )
)

;; Core Document Registration - Primary Implementation
(define-public (submit-manuscript (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (next-document-id (+ (var-get manuscript-counter) u1))
    )
    ;; Parameter Validation Suite
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Document Registration Process
    (map-insert manuscript-repository
      { document-id: next-document-id }
      {
        document-title: title,
        document-creator: tx-sender,
        document-size: size,
        creation-block: block-height,
        document-summary: summary,
        document-tags: tags
      }
    )

    ;; Creator Access Grant
    (map-insert permission-matrix
      { document-id: next-document-id, user: tx-sender }
      { has-access: true }
    )

    ;; Counter Update
    (var-set manuscript-counter next-document-id)
    (ok next-document-id)
  )
)

;; Submission Validation Framework
(define-public (verify-submission-criteria (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title Format Verification
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)

    ;; Size Range Verification  
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)

    ;; Summary Format Verification
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)

    ;; Tag Collection Verification
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Validation Complete
    (ok true)
  )
)

;; Alternative Document Registration Method
(define-public (archive-new-document (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (document-id (+ (var-get manuscript-counter) u1))
    )
    ;; Input Validation Block
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Document Archival Process
    (map-insert manuscript-repository
      { document-id: document-id }
      {
        document-title: title,
        document-creator: tx-sender,
        document-size: size,
        creation-block: block-height,
        document-summary: summary,
        document-tags: tags
      }
    )

    ;; Initial Permission Assignment
    (map-insert permission-matrix
      { document-id: document-id, user: tx-sender }
      { has-access: true }
    )

    ;; Global Counter Increment
    (var-set manuscript-counter document-id)
    (ok document-id)
  )
)

;; Document Metadata Modification System
(define-public (modify-document-details (doc-id uint) (updated-title (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (current-document (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Existence and Authorization Checks
    (asserts! (document-exists doc-id) ERR_DOCUMENT_NOT_FOUND)
    (asserts! (is-eq (get document-creator current-document) tx-sender) ERR_PERMISSION_DENIED)

    ;; Updated Data Validation
    (asserts! (> (len updated-title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> updated-size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< updated-size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len updated-summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_TITLE_FORMAT)

    ;; Document Update Operation
    (map-set manuscript-repository
      { document-id: doc-id }
      (merge current-document { 
        document-title: updated-title, 
        document-size: updated-size, 
        document-summary: updated-summary, 
        document-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Document Removal Function
(define-public (remove-manuscript (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Authorization Verification
    (asserts! (document-exists doc-id) ERR_DOCUMENT_NOT_FOUND)
    (asserts! (is-eq (get document-creator document-record) tx-sender) ERR_PERMISSION_DENIED)

    ;; Document Deletion
    (map-delete manuscript-repository { document-id: doc-id })
    (ok true)
  )
)

;; Document Summary Retrieval
(define-public (fetch-document-summary (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get document-summary document-record))
  )
)

;; Essential Document Information Retrieval
(define-public (get-document-essentials (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Basic Information Package
    (ok {
      document-title: (get document-title document-record),
      document-creator: (get document-creator document-record),
      document-size: (get document-size document-record)
    })
  )
)

;; Minimal Document Data Retrieval
(define-public (get-document-minimal (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Minimal Information Package for Performance Optimization
    (ok {
      document-title: (get document-title document-record),
      document-creator: (get document-creator document-record)
    })
  )
)

;; Complete Document Metadata Retrieval
(define-public (build-document-profile (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Comprehensive Data Structure
    (ok {
      title: (get document-title document-record),
      creator: (get document-creator document-record),
      size: (get document-size document-record),
      summary: (get document-summary document-record),
      tags: (get document-tags document-record)
    })
  )
)

;; User Interface Data Structure Generator
(define-public (generate-display-data (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; UI-Optimized Data Structure
    (ok {
      page-title: "Quantum Manuscript Details",
      document-title: (get document-title document-record),
      document-creator: (get document-creator document-record),
      document-summary: (get document-summary document-record),
      document-tags: (get document-tags document-record)
    })
  )
)

;; Enhanced Document View Generator
(define-public (create-document-view (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? manuscript-repository { document-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Enhanced View Structure
    (ok {
      title: (get document-title document-record),
      creator: (get document-creator document-record),
      size: (get document-size document-record),
      summary: (get document-summary document-record),
      tags: (get document-tags document-record)
    })
  )
)

