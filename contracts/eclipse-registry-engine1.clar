;; eclipse-registry-engine
;; Handles creation, modification, ownership transfer, and secure storage of quantum assets
;; Built with robust validation mechanisms and permission-based architecture

;; -----------------------------
;; System Configuration Constants  
;; -----------------------------

;; Protocol administrator principal (established during contract deployment)
(define-constant PROTOCOL-OWNER tx-sender)

;; Operation result constants for standardized error handling
(define-constant ERR-ASSET-MISSING (err u301))
(define-constant ERR-DUPLICATE-ASSET (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-INVALID-SIZE-PARAMETER (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERR-SECURITY-VIOLATION (err u308))

;; -----------------------------
;; Global State Variables
;; -----------------------------

;; Registry counter tracking total registered assets
(define-data-var global-asset-counter uint u0)

;; Core asset registry mapping structure
(define-map quantum-asset-registry
  { asset-id: uint }
  {
    identifier: (string-ascii 64),
    owner: principal,
    size-metric: uint,
    block-registered: uint,
    description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for asset visibility
(define-map access-control-matrix
  { asset-id: uint, accessor: principal }
  { has-access: bool }
)

;; -----------------------------
;; Private Utility Functions
;; -----------------------------

;; Validate if caller is the asset owner
(define-private (is-asset-owner? (asset-id uint) (caller principal))
  (match (map-get? quantum-asset-registry { asset-id: asset-id })
    registry-data (is-eq (get owner registry-data) caller)
    false
  )
)

;; Retrieve size metric for specified asset
(define-private (get-asset-size-metric (asset-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? quantum-asset-registry { asset-id: asset-id })
    )
  )
)

;; Validate individual tag format and constraints
(define-private (is-valid-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection structure
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag? tags)) (len tags))
  )
)

;; Verify string length within specified boundaries
(define-private (check-string-bounds (input (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len input) min-length)
    (<= (len input) max-length)
  )
)

;; Safely increment the global asset counter
(define-private (advance-counter)
  (let ((current-count (var-get global-asset-counter)))
    (var-set global-asset-counter (+ current-count u1))
    (ok current-count)
  )
)

;; Verify asset existence in registry
(define-private (asset-exists? (asset-id uint))
  (is-some (map-get? quantum-asset-registry { asset-id: asset-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validate identifier string format compliance
(define-public (validate-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Execute ownership transfer to new principal
(define-public (execute-ownership-transfer (asset-id uint) (target-owner principal))
  (let
    (
      (registry-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    ;; Verify asset exists and caller has ownership rights
    (asserts! (asset-exists? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get owner registry-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership change in registry
    (map-set quantum-asset-registry
      { asset-id: asset-id }
      (merge registry-data { owner: target-owner })
    )
    (ok true)
  )
)

;; Create and register new quantum asset in system
(define-public (create-quantum-asset (identifier (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get global-asset-counter) u1))
    )
    ;; Comprehensive input validation suite
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-INVALID-SIZE-PARAMETER)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? tag-collection) ERR-INVALID-IDENTIFIER)

    ;; Insert new asset into registry system
    (map-insert quantum-asset-registry
      { asset-id: next-asset-id }
      {
        identifier: identifier,
        owner: tx-sender,
        size-metric: size-metric,
        block-registered: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert access-control-matrix
      { asset-id: next-asset-id, accessor: tx-sender }
      { has-access: true }
    )

    ;; Update global counter and return asset identifier
    (var-set global-asset-counter next-asset-id)
    (ok next-asset-id)
  )
)

;; Retrieve asset description field
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (ok (get description registry-data))
  )
)

;; Check access permissions for specified user
(define-public (check-access-rights (asset-id uint) (accessor principal))
  (let
    (
      (access-data (map-get? access-control-matrix { asset-id: asset-id, accessor: accessor }))
    )
    (ok (is-some access-data))
  )
)

;; Count tags associated with asset
(define-public (get-tag-count (asset-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (ok (len (get tag-collection registry-data)))
  )
)

;; Update existing asset properties with new values
(define-public (update-asset-properties (asset-id uint) (new-identifier (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (registry-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    ;; Comprehensive validation and authorization checks
    (asserts! (asset-exists? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get owner registry-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-INVALID-SIZE-PARAMETER)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? new-tag-collection) ERR-INVALID-IDENTIFIER)

    ;; Apply updates to registry entry
    (map-set quantum-asset-registry
      { asset-id: asset-id }
      (merge registry-data { 
        identifier: new-identifier, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanently delete asset from registry system
(define-public (delete-quantum-asset (asset-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    ;; Validate existence and ownership before deletion
    (asserts! (asset-exists? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get owner registry-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Remove asset from registry permanently
    (map-delete quantum-asset-registry { asset-id: asset-id })
    (ok true)
  )
)

