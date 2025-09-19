;; infinite-data-fortress

;; =========================================
;; Administrative Configuration and System Variables
;; =========================================

;; Master vault controller designation
(define-constant VAULT-MASTER-CONTROLLER tx-sender)

;; System operational response indicators
(define-constant ERR-INVALID-ASSET-SCALE (err u304))
(define-constant ERR-ACCESS-FORBIDDEN (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-CONTROLLER-ONLY-ACTION (err u307))
(define-constant ERR-VIEWING-ACCESS-DENIED (err u308))
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-DUPLICATE (err u302))
(define-constant ERR-INVALID-ASSET-LABEL (err u303))

;; Total archived assets counter variable
(define-data-var total-archived-assets uint u0)

;; =========================================
;; Primary Data Structure Definitions
;; =========================================

;; Central vault storage mapping for all archived assets
(define-map vault-storage-registry
  { asset-key: uint }
  {
    asset-label: (string-ascii 64),
    creator-address: principal,
    scale-factor: uint,
    creation-block: uint,
    descriptive-data: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for vault viewing permissions
(define-map vault-access-control
  { asset-key: uint, accessor: principal }
  { access-granted: bool }
)

;; =========================================
;; Internal Validation and Helper Functions
;; =========================================

;; Verifies existence of asset within vault registry
(define-private (asset-exists-in-vault? (asset-key uint))
  (is-some (map-get? vault-storage-registry { asset-key: asset-key }))
)

;; Confirms creator authority for specific vault asset
(define-private (verify-creator-authority? (asset-key uint) (creator-address principal))
  (match (map-get? vault-storage-registry { asset-key: asset-key })
    asset-record (is-eq (get creator-address asset-record) creator-address)
    false
  )
)

;; Extracts scale factor from vault asset record
(define-private (extract-asset-scale (asset-key uint))
  (default-to u0 
    (get scale-factor 
      (map-get? vault-storage-registry { asset-key: asset-key })
    )
  )
)

;; Validates tag collection integrity and constraints
(define-private (verify-tag-collection-validity? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-single-tag? tag-collection)) (len tag-collection))
  )
)

;; Individual tag validation for system compliance
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; String field validation with length boundary checks
(define-private (validate-string-boundaries (string-value (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len string-value) min-bound)
    (<= (len string-value) max-bound)
  )
)

;; Asset counter increment with previous value return
(define-private (increment-asset-counter)
  (let ((previous-count (var-get total-archived-assets)))
    (var-set total-archived-assets (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Archives new asset into the ethereal vault system
(define-public (archive-new-asset (asset-label (string-ascii 64)) (scale-factor uint) (descriptive-data (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-key (+ (var-get total-archived-assets) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len asset-label) u0) (< (len asset-label) u65)) ERR-INVALID-ASSET-LABEL)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) ERR-INVALID-ASSET-SCALE)
    (asserts! (and (> (len descriptive-data) u0) (< (len descriptive-data) u129)) ERR-INVALID-ASSET-LABEL)
    (asserts! (verify-tag-collection-validity? tag-collection) ERR-INVALID-ASSET-LABEL)

    ;; Store asset record in vault registry
    (map-insert vault-storage-registry
      { asset-key: next-asset-key }
      {
        asset-label: asset-label,
        creator-address: tx-sender,
        scale-factor: scale-factor,
        creation-block: block-height,
        descriptive-data: descriptive-data,
        tag-collection: tag-collection
      }
    )

    ;; Establish creator access permissions
    (map-insert vault-access-control
      { asset-key: next-asset-key, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update vault asset counter
    (var-set total-archived-assets next-asset-key)
    (ok next-asset-key)
  )
)

;; Extracts descriptive data from specified vault asset
(define-public (extract-asset-description (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-storage-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-data asset-record))
  )
)

;; Validates accessor permissions for vault asset
(define-public (validate-access-permissions (asset-key uint) (accessor principal))
  (let
    (
      (permission-record (map-get? vault-access-control { asset-key: asset-key, accessor: accessor }))
    )
    (ok (is-some permission-record))
  )
)

;; Counts total tags associated with vault asset
(define-public (calculate-tag-count (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-storage-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tag-collection asset-record)))
  )
)

;; Validates asset label format compliance
(define-public (validate-label-format (asset-label (string-ascii 64)))
  (ok (and (> (len asset-label) u0) (<= (len asset-label) u64)))
)

;; Transfers asset ownership to designated recipient
(define-public (transfer-asset-ownership (asset-key uint) (new-owner principal))
  (let
    (
      (asset-record (unwrap! (map-get? vault-storage-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-address asset-record) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Execute ownership transfer
    (map-set vault-storage-registry
      { asset-key: asset-key }
      (merge asset-record { creator-address: new-owner })
    )
    (ok true)
  )
)

;; Updates comprehensive asset metadata information
(define-public (update-asset-metadata (asset-key uint) (new-label (string-ascii 64)) (new-scale-factor uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? vault-storage-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-exists-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-address asset-record) tx-sender) ERR-ACCESS-FORBIDDEN)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-INVALID-ASSET-LABEL)
    (asserts! (and (> new-scale-factor u0) (< new-scale-factor u1000000000)) ERR-INVALID-ASSET-SCALE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-ASSET-LABEL)
    (asserts! (verify-tag-collection-validity? new-tags) ERR-INVALID-ASSET-LABEL)

    ;; Execute metadata update operation
    (map-set vault-storage-registry
      { asset-key: asset-key }
      (merge asset-record { 
        asset-label: new-label, 
        scale-factor: new-scale-factor, 
        descriptive-data: new-description, 
        tag-collection: new-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes asset from vault registry
(define-public (remove-vault-asset (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-storage-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-address asset-record) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Execute permanent asset removal
    (map-delete vault-storage-registry { asset-key: asset-key })
    (ok true)
  )
)

