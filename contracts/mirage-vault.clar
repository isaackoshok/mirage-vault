;; Mirage Vault Interface - Illusion-themed but solid functionality
;; Supports creator-controlled access patterns and hierarchical classification systems
;; Maintains immutable registration timestamps and dimensional attribute tracking


;; -----------------------------
;; Core State Variables
;; -----------------------------

;; Global sequence tracker for vault entries
(define-data-var vault-sequence-id uint u0)

;; Main asset registry mapping structure  
(define-map zephyr-asset-vault
  { asset-uid: uint }
  {
    title: (string-ascii 64),
    creator: principal, 
    metric-value: uint,
    genesis-height: uint,
    description: (string-ascii 128),
    taxonomy-labels: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for viewing permissions
(define-map access-control-matrix
  { asset-uid: uint, accessor: principal }
  { has-access: bool }
)


;; -----------------------------
;; System Constants and Error Codes  
;; -----------------------------

;; Contract deployer has administrative privileges
(define-constant VAULT-ADMIN tx-sender)

;; Comprehensive error code definitions
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-EXISTS (err u302))
(define-constant ERR-TITLE-INVALID (err u303))
(define-constant ERR-METRIC-INVALID (err u304))
(define-constant ERR-UNAUTHORIZED (err u305))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))


;; -----------------------------
;; Internal Helper Functions
;; -----------------------------

;; Text validation utility with boundary checks
(define-private (check-text-boundaries (input-text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len input-text) min-len)
    (<= (len input-text) max-len)
  )
)

;; Sequence identifier management function
(define-private (advance-sequence-counter)
  (let ((current-seq (var-get vault-sequence-id)))
    (var-set vault-sequence-id (+ current-seq u1))
    (ok current-seq)
  )
)

;; Asset existence verification utility
(define-private (asset-exists-in-vault? (asset-uid uint))
  (is-some (map-get? zephyr-asset-vault { asset-uid: asset-uid }))
)

;; Creator authorization verification
(define-private (verify-creator-authority? (asset-uid uint) (caller principal))
  (match (map-get? zephyr-asset-vault { asset-uid: asset-uid })
    vault-record (is-eq (get creator vault-record) caller)
    false
  )
)

;; Metric value extraction utility
(define-private (extract-asset-metric (asset-uid uint))
  (default-to u0 
    (get metric-value 
      (map-get? zephyr-asset-vault { asset-uid: asset-uid })
    )
  )
)

;; Single taxonomy label validation
(define-private (validate-taxonomy-label? (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Complete taxonomy validation function
(define-private (validate-taxonomy-set? (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter validate-taxonomy-label? labels)) (len labels))
  )
)


;; -----------------------------
;; Public Interface Implementation
;; -----------------------------

;; Asset registration with comprehensive metadata
(define-public (mint-zephyr-asset (title (string-ascii 64)) (metric-value uint) (description (string-ascii 128)) (taxonomy-labels (list 10 (string-ascii 32))))
  (let
    (
      (next-uid (+ (var-get vault-sequence-id) u1))
    )
    ;; Input validation checkpoint
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-TITLE-INVALID)
    (asserts! (and (> metric-value u0) (< metric-value u1000000000)) ERR-METRIC-INVALID)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-TITLE-INVALID)
    (asserts! (validate-taxonomy-set? taxonomy-labels) ERR-TITLE-INVALID)

    ;; Vault record creation
    (map-insert zephyr-asset-vault
      { asset-uid: next-uid }
      {
        title: title,
        creator: tx-sender,
        metric-value: metric-value,
        genesis-height: block-height,
        description: description,
        taxonomy-labels: taxonomy-labels
      }
    )

    ;; Initial access permission setup
    (map-insert access-control-matrix
      { asset-uid: next-uid, accessor: tx-sender }
      { has-access: true }
    )

    ;; Counter advancement
    (var-set vault-sequence-id next-uid)
    (ok next-uid)
  )
)

;; Creator privilege transfer mechanism
(define-public (reassign-creator-authority (asset-uid uint) (new-creator principal))
  (let
    (
      (vault-record (unwrap! (map-get? zephyr-asset-vault { asset-uid: asset-uid }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-uid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator vault-record) tx-sender) ERR-UNAUTHORIZED)

    ;; Update vault with new creator
    (map-set zephyr-asset-vault
      { asset-uid: asset-uid }
      (merge vault-record { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata modification
(define-public (update-asset-metadata (asset-uid uint) (new-title (string-ascii 64)) (new-metric uint) (new-description (string-ascii 128)) (new-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (vault-record (unwrap! (map-get? zephyr-asset-vault { asset-uid: asset-uid }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation sequence
    (asserts! (asset-exists-in-vault? asset-uid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator vault-record) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-TITLE-INVALID)
    (asserts! (and (> new-metric u0) (< new-metric u1000000000)) ERR-METRIC-INVALID)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-TITLE-INVALID)
    (asserts! (validate-taxonomy-set? new-taxonomy) ERR-TITLE-INVALID)

    ;; Apply metadata updates
    (map-set zephyr-asset-vault
      { asset-uid: asset-uid }
      (merge vault-record { 
        title: new-title, 
        metric-value: new-metric, 
        description: new-description, 
        taxonomy-labels: new-taxonomy 
      })
    )
    (ok true)
  )
)

;; Asset removal from vault system
(define-public (purge-vault-asset (asset-uid uint))
  (let
    (
      (vault-record (unwrap! (map-get? zephyr-asset-vault { asset-uid: asset-uid }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-uid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator vault-record) tx-sender) ERR-UNAUTHORIZED)

    ;; Execute asset deletion
    (map-delete zephyr-asset-vault { asset-uid: asset-uid })
    (ok true)
  )
)

;; Description retrieval interface
(define-public (fetch-asset-description (asset-uid uint))
  (let
    (
      (vault-record (unwrap! (map-get? zephyr-asset-vault { asset-uid: asset-uid }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description vault-record))
  )
)

;; Access permission verification service
(define-public (check-access-privileges (asset-uid uint) (accessor principal))
  (let
    (
      (access-record (map-get? access-control-matrix { asset-uid: asset-uid, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Taxonomy count calculation utility
(define-public (calculate-taxonomy-count (asset-uid uint))
  (let
    (
      (vault-record (unwrap! (map-get? zephyr-asset-vault { asset-uid: asset-uid }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get taxonomy-labels vault-record)))
  )
)

;; Title format validation service
(define-public (validate-asset-title (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

