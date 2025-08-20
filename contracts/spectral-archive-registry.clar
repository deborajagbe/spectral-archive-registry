;; Spectral Archive Proto
;; The registry system for managing spectral artifacts with comprehensive authorization,
;; secure storage mechanisms, and granular access control. Features atomic operations for 
;; artifact creation, modification, and ownership transfers with built-in validation layers.

;; Response error definitions for operation feedback
(define-constant INVALID-IDENTIFIER-FORMAT (err u303))
(define-constant INVALID-MAGNITUDE-VALUE (err u304))
(define-constant UNAUTHORIZED-OPERATION (err u305))
(define-constant INVALID-RECIPIENT-TARGET (err u306))
(define-constant RESTRICTED-ADMIN-ACCESS (err u307))
(define-constant ACCESS-CONTROL-VIOLATION (err u308))
(define-constant ARTIFACT-DOES-NOT-EXIST (err u301))
(define-constant DUPLICATE-ARTIFACT-EXISTS (err u302))

;; Protocol administrator principal (immutable after deployment)
(define-constant PROTOCOL-ADMIN tx-sender)

;; Registry state tracking
(define-data-var total-artifact-count uint u0)

;; Core artifact registry data structure
(define-map spectral-archive
  { artifact-id: uint }
  {
    identifier: (string-ascii 64),
    creator: principal,
    magnitude: uint,
    creation-height: uint,
    description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Authorization control matrix
(define-map access-control-list
  { artifact-id: uint, accessor: principal }
  { has-access: bool }
)

;; Internal validation for creator verification
(define-private (confirm-creator-rights? (artifact-id uint) (creator principal))
  (match (map-get? spectral-archive { artifact-id: artifact-id })
    archive-record (is-eq (get creator archive-record) creator)
    false
  )
)

;; Magnitude value extraction helper
(define-private (get-magnitude-value (artifact-id uint))
  (default-to u0 
    (get magnitude 
      (map-get? spectral-archive { artifact-id: artifact-id })
    )
  )
)

;; Tag format validation function
(define-private (validate-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Complete tag collection validation
(define-private (validate-tag-collection? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-format? tag-collection)) (len tag-collection))
  )
)

;; String length boundary verification
(define-private (verify-string-boundaries (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Registry counter increment with safety
(define-private (advance-counter-safely)
  (let ((current-count (var-get total-artifact-count)))
    (var-set total-artifact-count (+ current-count u1))
    (ok current-count)
  )
)

;; Artifact existence verification
(define-private (artifact-exists? (artifact-id uint))
  (is-some (map-get? spectral-archive { artifact-id: artifact-id }))
)

;; Public identifier format validation
(define-public (validate-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Access permission verification interface
(define-public (check-access-permissions (artifact-id uint) (accessor principal))
  (let
    (
      (access-record (map-get? access-control-list { artifact-id: artifact-id, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Artifact description retrieval function
(define-public (retrieve-artifact-description (artifact-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? spectral-archive { artifact-id: artifact-id }) ARTIFACT-DOES-NOT-EXIST))
    )
    (ok (get description archive-record))
  )
)

;; Tag collection size calculator
(define-public (calculate-tag-count (artifact-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? spectral-archive { artifact-id: artifact-id }) ARTIFACT-DOES-NOT-EXIST))
    )
    (ok (len (get tag-collection archive-record)))
  )
)

;; New artifact registration system
(define-public (register-new-artifact (identifier (string-ascii 64)) (magnitude uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifact-count) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) INVALID-IDENTIFIER-FORMAT)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) INVALID-MAGNITUDE-VALUE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) INVALID-IDENTIFIER-FORMAT)
    (asserts! (validate-tag-collection? tag-collection) INVALID-IDENTIFIER-FORMAT)

    ;; Archive record creation
    (map-insert spectral-archive
      { artifact-id: next-artifact-id }
      {
        identifier: identifier,
        creator: tx-sender,
        magnitude: magnitude,
        creation-height: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Creator access initialization
    (map-insert access-control-list
      { artifact-id: next-artifact-id, accessor: tx-sender }
      { has-access: true }
    )

    ;; Counter update and return
    (var-set total-artifact-count next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Ownership transfer mechanism
(define-public (transfer-artifact-ownership (artifact-id uint) (new-creator principal))
  (let
    (
      (archive-record (unwrap! (map-get? spectral-archive { artifact-id: artifact-id }) ARTIFACT-DOES-NOT-EXIST))
    )
    (asserts! (artifact-exists? artifact-id) ARTIFACT-DOES-NOT-EXIST)
    (asserts! (is-eq (get creator archive-record) tx-sender) UNAUTHORIZED-OPERATION)

    ;; Ownership update execution
    (map-set spectral-archive
      { artifact-id: artifact-id }
      (merge archive-record { creator: new-creator })
    )
    (ok true)
  )
)

;; Archive record modification system
(define-public (update-artifact-metadata (artifact-id uint) (new-identifier (string-ascii 64)) (new-magnitude uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (archive-record (unwrap! (map-get? spectral-archive { artifact-id: artifact-id }) ARTIFACT-DOES-NOT-EXIST))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-exists? artifact-id) ARTIFACT-DOES-NOT-EXIST)
    (asserts! (is-eq (get creator archive-record) tx-sender) UNAUTHORIZED-OPERATION)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) INVALID-IDENTIFIER-FORMAT)
    (asserts! (and (> new-magnitude u0) (< new-magnitude u1000000000)) INVALID-MAGNITUDE-VALUE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) INVALID-IDENTIFIER-FORMAT)
    (asserts! (validate-tag-collection? new-tag-collection) INVALID-IDENTIFIER-FORMAT)

    ;; Metadata update execution
    (map-set spectral-archive
      { artifact-id: artifact-id }
      (merge archive-record { 
        identifier: new-identifier, 
        magnitude: new-magnitude, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanent artifact removal function
(define-public (delete-artifact-permanently (artifact-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? spectral-archive { artifact-id: artifact-id }) ARTIFACT-DOES-NOT-EXIST))
    )
    (asserts! (artifact-exists? artifact-id) ARTIFACT-DOES-NOT-EXIST)
    (asserts! (is-eq (get creator archive-record) tx-sender) UNAUTHORIZED-OPERATION)

    ;; Archive removal execution
    (map-delete spectral-archive { artifact-id: artifact-id })
    (ok true)
  )
)

