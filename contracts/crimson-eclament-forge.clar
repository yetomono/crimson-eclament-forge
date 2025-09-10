;; crimson-eclement-forge
;; A comprehensive system for managing digital asset records with enhanced security protocols

;; =========================================
;; Administrative Access Control System
;; =========================================

;; Primary system administrator wallet address
(define-constant CONTRACT-OWNER tx-sender)

;; =========================================
;; System Error Response Definitions
;; =========================================

;; Asset validation failure responses
(define-constant ERR-ASSET-SIZE-VIOLATION (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-RECIPIENT-INVALID (err u306))
(define-constant ERR-OWNER-OPERATION-BLOCKED (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ASSET (err u302))
(define-constant ERR-NAME-VALIDATION-FAILED (err u303))

;; =========================================
;; Database Storage Structures
;; =========================================

;; Access control matrix for asset visibility management
(define-map access-control-matrix
  { asset-id: uint, authorized-user: principal }
  { access-granted: bool }
)

;; Main asset database with comprehensive metadata storage
(define-map quantum-asset-database
  { asset-id: uint }
  {
    asset-name: (string-ascii 64),
    creator: principal,
    size-parameter: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Global counter for tracking total registered assets
(define-data-var total-registered-assets uint u0)

;; =========================================
;; Internal Validation Functions
;; =========================================

;; Verifies existence of asset in the quantum database
(define-private (asset-exists-in-registry? (asset-id uint))
  (is-some (map-get? quantum-asset-database { asset-id: asset-id }))
)

;; Confirms if caller is the original asset creator
(define-private (validate-creator-ownership? (asset-id uint) (caller principal))
  (match (map-get? quantum-asset-database { asset-id: asset-id })
    asset-record (is-eq (get creator asset-record) caller)
    false
  )
)

;; Extracts size parameter from asset record
(define-private (extract-asset-size (asset-id uint))
  (default-to u0 
    (get size-parameter 
      (map-get? quantum-asset-database { asset-id: asset-id })
    )
  )
)

;; Validates tag collection integrity and constraints
(define-private (verify-tag-collection-integrity? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-individual-tag? tag-list)) (len tag-list))
  )
)

;; Ensures individual tag meets system specifications
(define-private (validate-individual-tag? (tag-element (string-ascii 32)))
  (and 
    (> (len tag-element) u0)
    (< (len tag-element) u33)
  )
)

;; Performs comprehensive string field validation with boundaries
(define-private (validate-string-boundaries (text-input (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-input) min-chars)
    (<= (len text-input) max-chars)
  )
)

;; Increments global asset counter and returns previous value
(define-private (increment-asset-counter)
  (let ((previous-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Primary asset registration endpoint with comprehensive validation
(define-public (create-quantum-asset (asset-name (string-ascii 64)) (size-parameter uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-identifier (+ (var-get total-registered-assets) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len asset-name) u0) (< (len asset-name) u65)) ERR-NAME-VALIDATION-FAILED)
    (asserts! (and (> size-parameter u0) (< size-parameter u1000000000)) ERR-ASSET-SIZE-VIOLATION)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-NAME-VALIDATION-FAILED)
    (asserts! (verify-tag-collection-integrity? tag-collection) ERR-NAME-VALIDATION-FAILED)

    ;; Insert new asset record into quantum database
    (map-insert quantum-asset-database
      { asset-id: next-asset-identifier }
      {
        asset-name: asset-name,
        creator: tx-sender,
        size-parameter: size-parameter,
        creation-block: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Establish initial access permissions for creator
    (map-insert access-control-matrix
      { asset-id: next-asset-identifier, authorized-user: tx-sender }
      { access-granted: true }
    )

    ;; Update global asset tracking counter
    (var-set total-registered-assets next-asset-identifier)
    (ok next-asset-identifier)
  )
)

;; Asset description retrieval with security validation
(define-public (fetch-asset-description (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-record))
  )
)

;; Access permission verification for specific user-asset combinations
(define-public (check-user-permissions (asset-id uint) (target-user principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { asset-id: asset-id, authorized-user: target-user }))
    )
    (ok (is-some permission-record))
  )
)

;; Tag collection size calculation for specified asset
(define-public (calculate-tag-count (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tag-collection asset-record)))
  )
)

;; Asset name format validation utility
(define-public (validate-asset-name-format (asset-name (string-ascii 64)))
  (ok (and (> (len asset-name) u0) (<= (len asset-name) u64)))
)

;; Ownership transfer mechanism with authorization checks
(define-public (transfer-asset-ownership (asset-id uint) (new-creator principal))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-registry? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership transfer in quantum database
    (map-set quantum-asset-database
      { asset-id: asset-id }
      (merge asset-record { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata update system
(define-public (update-asset-metadata (asset-id uint) (new-name (string-ascii 64)) (new-size-parameter uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Security and validation checkpoint sequence
    (asserts! (asset-exists-in-registry? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-name) u0) (< (len new-name) u65)) ERR-NAME-VALIDATION-FAILED)
    (asserts! (and (> new-size-parameter u0) (< new-size-parameter u1000000000)) ERR-ASSET-SIZE-VIOLATION)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-NAME-VALIDATION-FAILED)
    (asserts! (verify-tag-collection-integrity? new-tag-collection) ERR-NAME-VALIDATION-FAILED)

    ;; Execute comprehensive metadata update operation
    (map-set quantum-asset-database
      { asset-id: asset-id }
      (merge asset-record { 
        asset-name: new-name, 
        size-parameter: new-size-parameter, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Complete asset removal from quantum registry
(define-public (delete-quantum-asset (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-registry? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent asset deletion from quantum database
    (map-delete quantum-asset-database { asset-id: asset-id })
    (ok true)
  )
)

