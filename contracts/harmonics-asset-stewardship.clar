;; Harmonics Asset Stewardship Protocol
;; A registry system for managing unique digital assets with comprehensive metadata tracking

;; -----------------------------
;; System Configuration
;; -----------------------------
(define-constant PROTOCOL-OWNER tx-sender)

;; Error handling constants for protocol operations
(define-constant ERR-ASSET-NOT-FOUND (err u401))
(define-constant ERR-ACCESS-DENIED (err u402))
(define-constant ERR-ASSET-EXISTS (err u403))
(define-constant ERR-INVALID-RECIPIENT (err u404))
(define-constant ERR-UNAUTHORIZED-ACTION (err u405))
(define-constant ERR-INVALID-VALUE (err u406))
(define-constant ERR-NO-PERMISSION (err u407))
(define-constant ERR-MALFORMED-INPUT (err u408))

;; -----------------------------
;; Storage Architecture
;; -----------------------------

;; Asset registry tracking total registered items
(define-data-var registry-size uint u0)

;; Core asset information storage
(define-map asset-vault
  { asset-id: uint }
  {
    title: (string-ascii 64),
    owner: principal,
    value: uint,
    created-at: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for asset visibility
(define-map access-control
  { asset-id: uint, viewer: principal }
  { has-access: bool }
)

;; -----------------------------
;; Internal Validation Layer
;; -----------------------------

;; Check if asset exists in registry
(define-private (asset-registered? (target-id uint))
  (is-some (map-get? asset-vault { asset-id: target-id }))
)

;; Validate single tag format
(define-private (valid-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive tag list validation
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter valid-tag-format? tag-list)) (len tag-list))
  )
)

;; String length boundary checking
(define-private (check-string-bounds (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Ownership verification function
(define-private (verify-ownership (target-id uint) (claimant principal))
  (match (map-get? asset-vault { asset-id: target-id })
    asset-info (is-eq (get owner asset-info) claimant)
    false
  )
)

;; Extract asset value helper
(define-private (get-asset-value (target-id uint))
  (default-to u0 
    (get value 
      (map-get? asset-vault { asset-id: target-id })
    )
  )
)

;; Registry counter increment utility
(define-private (increment-registry)
  (let ((current-count (var-get registry-size)))
    (var-set registry-size (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; Public Protocol Interface
;; -----------------------------

;; Asset registration endpoint
(define-public (create-asset (name (string-ascii 64)) (worth uint) (info (string-ascii 128)) (metadata (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get registry-size) u1))
    )
    ;; Input validation checks
    (asserts! (and (> (len name) u0) (< (len name) u65)) ERR-MALFORMED-INPUT)
    (asserts! (and (> worth u0) (< worth u1000000000)) ERR-INVALID-VALUE)
    (asserts! (and (> (len info) u0) (< (len info) u129)) ERR-MALFORMED-INPUT)
    (asserts! (validate-tag-collection metadata) ERR-MALFORMED-INPUT)

    ;; Store asset information
    (map-insert asset-vault
      { asset-id: next-id }
      {
        title: name,
        owner: tx-sender,
        value: worth,
        created-at: block-height,
        description: info,
        tags: metadata
      }
    )

    ;; Grant initial access to creator
    (map-insert access-control
      { asset-id: next-id, viewer: tx-sender }
      { has-access: true }
    )

    ;; Update registry counter
    (var-set registry-size next-id)
    (ok next-id)
  )
)

;; Ownership transfer function
(define-public (transfer-ownership (target-id uint) (new-owner principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered? target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NO-PERMISSION)

    ;; Update ownership record
    (map-set asset-vault
      { asset-id: target-id }
      (merge asset-data { owner: new-owner })
    )
    (ok true)
  )
)

;; Asset information modification
(define-public (modify-asset (target-id uint) (new-name (string-ascii 64)) (new-worth uint) (new-info (string-ascii 128)) (new-metadata (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation
    (asserts! (asset-registered? target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NO-PERMISSION)
    (asserts! (and (> (len new-name) u0) (< (len new-name) u65)) ERR-MALFORMED-INPUT)
    (asserts! (and (> new-worth u0) (< new-worth u1000000000)) ERR-INVALID-VALUE)
    (asserts! (and (> (len new-info) u0) (< (len new-info) u129)) ERR-MALFORMED-INPUT)
    (asserts! (validate-tag-collection new-metadata) ERR-MALFORMED-INPUT)

    ;; Apply modifications
    (map-set asset-vault
      { asset-id: target-id }
      (merge asset-data { 
        title: new-name, 
        value: new-worth, 
        description: new-info, 
        tags: new-metadata 
      })
    )
    (ok true)
  )
)

;; Asset removal function
(define-public (remove-asset (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered? target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NO-PERMISSION)

    ;; Delete asset record
    (map-delete asset-vault { asset-id: target-id })
    (ok true)
  )
)

;; Retrieve asset description
(define-public (get-asset-description (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-data))
  )
)

;; Check viewer access privileges
(define-public (check-access-rights (target-id uint) (viewer principal))
  (let
    (
      (access-data (map-get? access-control { asset-id: target-id, viewer: viewer }))
    )
    (ok (is-some access-data))
  )
)

;; Count asset metadata tags
(define-public (count-asset-tags (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tags asset-data)))
  )
)

;; Title format validation
(define-public (verify-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Additional utility functions for completeness

;; Get total registry count
(define-public (get-total-assets)
  (ok (var-get registry-size))
)

;; Check if principal is asset owner
(define-public (is-asset-owner (target-id uint) (candidate principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (is-eq (get owner asset-data) candidate))
  )
)

;; Get asset creation block
(define-public (get-creation-block (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get created-at asset-data))
  )
)

;; Retrieve asset title
(define-public (get-asset-title (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get title asset-data))
  )
)

;; Get asset value
(define-public (retrieve-asset-value (target-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get value asset-data))
  )
)

;; Grant access permissions
(define-public (grant-viewer-access (target-id uint) (viewer principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-vault { asset-id: target-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered? target-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NO-PERMISSION)

    (ok true)
  )
)

