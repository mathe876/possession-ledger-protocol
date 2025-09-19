;; Possession Ledger Protocol
;; Advanced blockchain-based system for managing unique digital possessions with comprehensive metadata tracking
;; Provides secure ownership verification, permission controls, and detailed asset management capabilities

;; Core system constants and administrative controls
(define-constant PROTOCOL_OWNER tx-sender)

;; System response codes for various operational outcomes
(define-constant ERR_POSSESSION_NOT_FOUND (err u301))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u307))
(define-constant ERR_DUPLICATE_POSSESSION (err u302))
(define-constant ERR_TITLE_VALIDATION_FAILED (err u303))
(define-constant ERR_SIZE_OUT_OF_BOUNDS (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_INVALID_RECIPIENT (err u306))
(define-constant ERR_VIEW_ACCESS_DENIED (err u308))

;; Global state management
(define-data-var total-possessions-registered uint u0)

;; Primary storage for possession metadata and attributes
(define-map possession-vault
  { possession-key: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    creation-block-height: uint,
    description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for possession viewing rights
(define-map access-control-matrix
  { possession-key: uint, user: principal }
  { viewing-enabled: bool }
)

;; Helper function to validate possession existence in vault
(define-private (possession-exists-check (possession-key uint))
  (is-some (map-get? possession-vault { possession-key: possession-key }))
)

;; Ownership verification utility function
(define-private (verify-creator-rights (possession-key uint) (user principal))
  (match (map-get? possession-vault { possession-key: possession-key })
    vault-entry (is-eq (get creator vault-entry) user)
    false
  )
)

;; Size metric extraction utility
(define-private (extract-size-metric (possession-key uint))
  (default-to u0 
    (get size-metric 
      (map-get? possession-vault { possession-key: possession-key })
    )
  )
)

;; Single classification tag format validator
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Complete classification tags collection validator
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; Text field boundary verification utility
(define-private (check-text-boundaries (text (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len text) minimum-length)
    (<= (len text) maximum-length)
  )
)

;; Counter increment with previous value return
(define-private (advance-possession-counter)
  (let ((previous-count (var-get total-possessions-registered)))
    (var-set total-possessions-registered (+ previous-count u1))
    (ok previous-count)
  )
)

;; Main possession registration interface
(define-public (register-new-possession (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-possession-id (+ (var-get total-possessions-registered) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR_SIZE_OUT_OF_BOUNDS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (validate-tag-collection classification-tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Create new possession vault entry
    (map-insert possession-vault
      { possession-key: next-possession-id }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        creation-block-height: block-height,
        description: description,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial viewing access to creator
    (map-insert access-control-matrix
      { possession-key: next-possession-id, user: tx-sender }
      { viewing-enabled: true }
    )

    ;; Update global possession counter
    (var-set total-possessions-registered next-possession-id)
    (ok next-possession-id)
  )
)

;; Description retrieval interface
(define-public (get-possession-description (possession-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? possession-vault { possession-key: possession-key }) ERR_POSSESSION_NOT_FOUND))
    )
    (ok (get description vault-entry))
  )
)

;; Access permission verification interface
(define-public (check-user-access (possession-key uint) (user principal))
  (let
    (
      (access-entry (map-get? access-control-matrix { possession-key: possession-key, user: user }))
    )
    (ok (is-some access-entry))
  )
)

;; Classification tags count interface
(define-public (get-tags-count (possession-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? possession-vault { possession-key: possession-key }) ERR_POSSESSION_NOT_FOUND))
    )
    (ok (len (get classification-tags vault-entry)))
  )
)

;; Title format validation interface
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Ownership transfer interface
(define-public (transfer-possession-ownership (possession-key uint) (new-creator principal))
  (let
    (
      (vault-entry (unwrap! (map-get? possession-vault { possession-key: possession-key }) ERR_POSSESSION_NOT_FOUND))
    )
    (asserts! (possession-exists-check possession-key) ERR_POSSESSION_NOT_FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute ownership transfer
    (map-set possession-vault
      { possession-key: possession-key }
      (merge vault-entry { creator: new-creator })
    )
    (ok true)
  )
)

;; Possession metadata modification interface
(define-public (update-possession-metadata (possession-key uint) (updated-title (string-ascii 64)) (updated-size-metric uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-entry (unwrap! (map-get? possession-vault { possession-key: possession-key }) ERR_POSSESSION_NOT_FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (possession-exists-check possession-key) ERR_POSSESSION_NOT_FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (and (> updated-size-metric u0) (< updated-size-metric u1000000000)) ERR_SIZE_OUT_OF_BOUNDS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (validate-tag-collection updated-tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Apply metadata updates
    (map-set possession-vault
      { possession-key: possession-key }
      (merge vault-entry { 
        title: updated-title, 
        size-metric: updated-size-metric, 
        description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Possession removal interface
(define-public (delete-possession (possession-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? possession-vault { possession-key: possession-key }) ERR_POSSESSION_NOT_FOUND))
    )
    (asserts! (possession-exists-check possession-key) ERR_POSSESSION_NOT_FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute possession deletion
    (map-delete possession-vault { possession-key: possession-key })
    (ok true)
  )
)

