;; phoenix-research-matrix
;; Implements secure cataloging with blockchain-based access control mechanisms

;; System Error Constants and Administrative Setup
(define-constant VAULT_OWNER tx-sender)
(define-constant ERROR_PERMISSION_DENIED (err u305))
(define-constant ERROR_MANUSCRIPT_TITLE_INVALID (err u303))
(define-constant ERROR_MANUSCRIPT_SIZE_INVALID (err u304))
(define-constant ERROR_USER_NOT_AUTHORIZED (err u300))
(define-constant ERROR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERROR_DUPLICATE_MANUSCRIPT (err u302))

;; Global Manuscript Tracking Variable
(define-data-var manuscript-counter uint u0)

;; Core Data Storage Maps for Manuscript Repository
(define-map manuscript-vault
  { manuscript-uid: uint }
  {
    manuscript-name: (string-ascii 80),
    manuscript-creator: principal,
    manuscript-bytes: uint,
    registration-height: uint,
    manuscript-summary: (string-ascii 256),
    manuscript-tags: (list 8 (string-ascii 40))
  }
)

(define-map permission-matrix
  { manuscript-uid: uint, scholar: principal }
  { viewing-permitted: bool }
)

;; Internal Validation and Helper Functions
(define-private (manuscript-registered (manuscript-uid uint))
  (is-some (map-get? manuscript-vault { manuscript-uid: manuscript-uid }))
)

(define-private (validate-single-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

(define-private (validate-tag-collection (tags (list 8 (string-ascii 40))))
  (and
    (> (len tags) u0)
    (<= (len tags) u8)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

(define-private (verify-manuscript-ownership (manuscript-uid uint) (creator principal))
  (match (map-get? manuscript-vault { manuscript-uid: manuscript-uid })
    manuscript-info (is-eq (get manuscript-creator manuscript-info) creator)
    false
  )
)

(define-private (extract-manuscript-size (manuscript-uid uint))
  (default-to u0 
    (get manuscript-bytes 
      (map-get? manuscript-vault { manuscript-uid: manuscript-uid })
    )
  )
)

;; Primary Manuscript Registration and Storage Function
(define-public (store-new-manuscript (name (string-ascii 80)) (bytes uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (manuscript-uid (+ (var-get manuscript-counter) u1))
    )
    ;; Comprehensive input validation suite
    (asserts! (> (len name) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len name) u81) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (> bytes u0) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (< bytes u2000000000) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (> (len summary) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len summary) u257) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (validate-tag-collection tags) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; Insert manuscript data into vault storage
    (map-insert manuscript-vault
      { manuscript-uid: manuscript-uid }
      {
        manuscript-name: name,
        manuscript-creator: tx-sender,
        manuscript-bytes: bytes,
        registration-height: block-height,
        manuscript-summary: summary,
        manuscript-tags: tags
      }
    )

    ;; Establish creator access permissions
    (map-insert permission-matrix
      { manuscript-uid: manuscript-uid, scholar: tx-sender }
      { viewing-permitted: true }
    )

    ;; Increment global manuscript counter
    (var-set manuscript-counter manuscript-uid)
    (ok manuscript-uid)
  )
)

;; Secondary manuscript registration implementation with enhanced structure
(define-public (archive-scholarly-work (name (string-ascii 80)) (bytes uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (manuscript-uid (+ (var-get manuscript-counter) u1))
    )
    ;; Extended validation protocol for all input parameters
    (asserts! (> (len name) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len name) u81) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (> bytes u0) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (< bytes u2000000000) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (> (len summary) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len summary) u257) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (validate-tag-collection tags) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; Store manuscript information in quantum vault
    (map-insert manuscript-vault
      { manuscript-uid: manuscript-uid }
      {
        manuscript-name: name,
        manuscript-creator: tx-sender,
        manuscript-bytes: bytes,
        registration-height: block-height,
        manuscript-summary: summary,
        manuscript-tags: tags
      }
    )

    ;; Initialize access control matrix
    (map-insert permission-matrix
      { manuscript-uid: manuscript-uid, scholar: tx-sender }
      { viewing-permitted: true }
    )

    ;; Update manuscript sequence tracker
    (var-set manuscript-counter manuscript-uid)
    (ok manuscript-uid)
  )
)

;; Manuscript Information Update and Revision Function
(define-public (revise-manuscript-details (manuscript-uid uint) (updated-name (string-ascii 80)) (updated-bytes uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Confirm manuscript exists in vault system
    (asserts! (manuscript-registered manuscript-uid) ERROR_MANUSCRIPT_NOT_FOUND)
    ;; Verify caller has modification rights
    (asserts! (is-eq (get manuscript-creator manuscript-info) tx-sender) ERROR_PERMISSION_DENIED)

    ;; Validate all updated field parameters
    (asserts! (> (len updated-name) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len updated-name) u81) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (> updated-bytes u0) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (< updated-bytes u2000000000) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (> (len updated-summary) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len updated-summary) u257) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (validate-tag-collection updated-tags) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; Execute metadata revision while preserving core attributes
    (map-set manuscript-vault
      { manuscript-uid: manuscript-uid }
      (merge manuscript-info { 
        manuscript-name: updated-name, 
        manuscript-bytes: updated-bytes, 
        manuscript-summary: updated-summary, 
        manuscript-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Manuscript Removal Function for Complete Archive Deletion
(define-public (remove-manuscript-from-vault (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Confirm manuscript presence in vault
    (asserts! (manuscript-registered manuscript-uid) ERROR_MANUSCRIPT_NOT_FOUND)
    ;; Verify deletion authorization
    (asserts! (is-eq (get manuscript-creator manuscript-info) tx-sender) ERROR_PERMISSION_DENIED)

    ;; Execute manuscript removal from quantum vault
    (map-delete manuscript-vault { manuscript-uid: manuscript-uid })
    (ok true)
  )
)

;; User Interface Display Generation Functions

;; Constructs formatted manuscript presentation for frontend systems
(define-public (build-manuscript-presentation (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Generate comprehensive display structure
    (ok {
      page-title: "Quantum Manuscript Details",
      manuscript-name: (get manuscript-name manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info),
      manuscript-summary: (get manuscript-summary manuscript-info),
      manuscript-tags: (get manuscript-tags manuscript-info)
    })
  )
)

;; Produces structured manuscript data for interface rendering systems
(define-public (construct-manuscript-display (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Build complete presentation object
    (ok {
      title: (get manuscript-name manuscript-info),
      author: (get manuscript-creator manuscript-info),
      size: (get manuscript-bytes manuscript-info),
      abstract: (get manuscript-summary manuscript-info),
      keywords: (get manuscript-tags manuscript-info)
    })
  )
)

;; Performance-Optimized Data Retrieval Functions

;; Efficient manuscript core information extraction
(define-public (fetch-manuscript-essentials (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return fundamental manuscript data only
    (ok {
      manuscript-name: (get manuscript-name manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info),
      manuscript-bytes: (get manuscript-bytes manuscript-info)
    })
  )
)
;; Optimized function for retrieving core manuscript identification data with reduced processing overhead

;; Minimal manuscript data lookup for high-performance scenarios
(define-public (get-manuscript-basics (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Deliver only critical identification fields for maximum efficiency
    (ok {
      manuscript-name: (get manuscript-name manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info)
    })
  )
)
;; Ultra-lightweight function providing essential manuscript identification with minimal computational cost

;; Dedicated manuscript summary extraction function
(define-public (extract-manuscript-summary (manuscript-uid uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERROR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get manuscript-summary manuscript-info))
  )
)

;; Complete Manuscript Submission Validation Framework
(define-public (validate-manuscript-data (name (string-ascii 80)) (bytes uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Execute comprehensive name validation checks
    (asserts! (> (len name) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len name) u81) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; Execute thorough size validation checks
    (asserts! (> bytes u0) ERROR_MANUSCRIPT_SIZE_INVALID)
    (asserts! (< bytes u2000000000) ERROR_MANUSCRIPT_SIZE_INVALID)

    ;; Execute complete summary validation checks
    (asserts! (> (len summary) u0) ERROR_MANUSCRIPT_TITLE_INVALID)
    (asserts! (< (len summary) u257) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; Execute comprehensive tag validation checks
    (asserts! (validate-tag-collection tags) ERROR_MANUSCRIPT_TITLE_INVALID)

    ;; All validation procedures completed successfully
    (ok true)
  )
)

