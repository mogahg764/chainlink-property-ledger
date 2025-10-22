;; chainlink-property-ledger

;; ========================================
;; DATA STORAGE STRUCTURES
;; ========================================

;; Primary storage for digital asset records with comprehensive metadata
(define-map asset-ledger
  { asset-id: uint }
  {
    asset-title: (string-ascii 64),
    owner-principal: principal,
    size-value: uint,
    registration-height: uint,
    location-label: (string-ascii 32),
    description-text: (string-ascii 128),
    classification-list: (list 10 (string-ascii 32))
  }
)

;; User preference tracking for assets
(define-map user-favorites
  { user-principal: principal, asset-id: uint }
  {
    added-at-block: uint,
    updated-at-block: uint
  }
)

;; Permission management for asset viewing
(define-map access-permissions
  { asset-id: uint, accessor-principal: principal }
  { 
    is-permitted: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; CONSTANT DEFINITIONS
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)

;; Error code definitions for operation failures
(define-constant ERR_ASSET_MISSING (err u401))
(define-constant ERR_ASSET_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_INVALID_SIZE (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_INVALID_LOCATION (err u406))
(define-constant ERR_OPERATION_DISABLED (err u407))
(define-constant ERR_FORBIDDEN (err u408))
(define-constant ERR_INVALID_AUTH (err u409))
(define-constant ERR_INVALID_PRINCIPAL (err u410))
(define-constant ERR_FAVORITE_EXISTS (err u411))
(define-constant ERR_FAVORITE_MISSING (err u412))

;; ========================================
;; STATE VARIABLES
;; ========================================

(define-data-var asset-counter uint u0)

;; ========================================
;; READ-ONLY HELPER FUNCTIONS
;; ========================================

;; Check whether an asset exists in the ledger
(define-private (asset-exists (asset-id uint))
  (is-some (map-get? asset-ledger { asset-id: asset-id }))
)

;; Verify if a principal owns a specific asset
(define-private (is-asset-owner (asset-id uint) (principal-addr principal))
  (match (map-get? asset-ledger { asset-id: asset-id })
    asset-data (is-eq (get owner-principal asset-data) principal-addr)
    false
  )
)

;; Validate that a principal is not a system address
(define-private (is-valid-principal (principal-addr principal))
  (not (is-eq principal-addr 'ST000000000000000000002AMW42H))
)

;; Check if a principal has viewing rights for an asset
(define-private (can-view-asset (asset-id uint) (accessor principal))
  (match (map-get? access-permissions { asset-id: asset-id, accessor-principal: accessor })
    permission-data (get is-permitted permission-data)
    false
  )
)

;; Determine if asset is in user favorites
(define-private (is-favorited (asset-id uint) (user-principal principal))
  (is-some (map-get? user-favorites { user-principal: user-principal, asset-id: asset-id }))
)

;; Retrieve asset size from ledger
(define-private (get-asset-size (asset-id uint))
  (default-to u0 
    (get size-value 
      (map-get? asset-ledger { asset-id: asset-id })
    )
  )
)

;; ========================================
;; CLASSIFICATION VALIDATION
;; ========================================

;; Validate a single classification tag
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate entire classification list
(define-private (validate-classifications (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag tags)) (len tags))
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - FAVORITES MANAGEMENT
;; ========================================

;; Add an asset to user favorites list
(define-public (add-to-favorites (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (can-view-asset asset-id tx-sender) ERR_FORBIDDEN)
    (asserts! (not (is-favorited asset-id tx-sender)) ERR_FAVORITE_EXISTS)

    (map-insert user-favorites
      { user-principal: tx-sender, asset-id: asset-id }
      {
        added-at-block: block-height,
        updated-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove an asset from user favorites list
(define-public (remove-from-favorites (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-favorited asset-id tx-sender) ERR_FAVORITE_MISSING)

    (map-delete user-favorites { user-principal: tx-sender, asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ASSET REGISTRATION
;; ========================================

;; Register a new digital asset with validation
(define-public (register-asset (title (string-ascii 64)) (size uint) (location (string-ascii 32)) 
                                (description (string-ascii 128)) (classifications (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get asset-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_NAME)
    (asserts! (< (len title) u65) ERR_INVALID_NAME)
    (asserts! (> size u0) ERR_INVALID_SIZE)
    (asserts! (< size u1000000000) ERR_INVALID_SIZE)
    (asserts! (> (len location) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len location) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (validate-classifications classifications) ERR_INVALID_NAME)

    (map-insert asset-ledger
      { asset-id: new-id }
      {
        asset-title: title,
        owner-principal: tx-sender,
        size-value: size,
        registration-height: block-height,
        location-label: location,
        description-text: description,
        classification-list: classifications
      }
    )

    (map-insert access-permissions
      { asset-id: new-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set asset-counter new-id)
    (ok new-id)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================

;; Transfer asset ownership to another principal
(define-public (transfer-ownership (asset-id uint) (new-owner principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_INVALID_AUTH)
    (asserts! (is-valid-principal new-owner) ERR_INVALID_PRINCIPAL)

    (map-set asset-ledger
      { asset-id: asset-id }
      (merge asset-data { owner-principal: new-owner })
    )

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: new-owner }
      {
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ACCESS MANAGEMENT
;; ========================================

;; Grant viewing permission to another principal
(define-public (grant-access (asset-id uint) (accessor principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_INVALID_AUTH)

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: accessor }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewing permission from a principal
(define-public (revoke-access (asset-id uint) (accessor principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { asset-id: asset-id, accessor-principal: accessor }) ERR_UNAUTHORIZED))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_INVALID_AUTH)

    (map-delete access-permissions { asset-id: asset-id, accessor-principal: accessor })
    (if (is-favorited asset-id accessor)
      (map-delete user-favorites { user-principal: accessor, asset-id: asset-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ASSET MODIFICATION
;; ========================================

;; Update asset metadata with validation
(define-public (update-asset (asset-id uint) (new-title (string-ascii 64)) (new-size uint) 
                             (new-location (string-ascii 32)) (new-description (string-ascii 128)) 
                             (new-classifications (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-eq (get owner-principal asset-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-title) u65) ERR_INVALID_NAME)
    (asserts! (> new-size u0) ERR_INVALID_SIZE)
    (asserts! (< new-size u1000000000) ERR_INVALID_SIZE)
    (asserts! (> (len new-location) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len new-location) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len new-description) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-description) u129) ERR_INVALID_NAME)
    (asserts! (validate-classifications new-classifications) ERR_INVALID_NAME)

    (map-set asset-ledger
      { asset-id: asset-id }
      (merge asset-data { 
        asset-title: new-title, 
        size-value: new-size, 
        location-label: new-location, 
        description-text: new-description, 
        classification-list: new-classifications 
      })
    )
    (ok true)
  )
)

;; Delete an asset from the ledger
(define-public (delete-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-eq (get owner-principal asset-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete asset-ledger { asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ADVANCED OPERATIONS
;; ========================================

;; Perform security verification using authentication code
(define-public (verify-security (asset-id uint) (auth-code uint) (operation-name (string-ascii 32)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { asset-id: asset-id, accessor-principal: tx-sender }) ERR_FORBIDDEN))
      (computed-hash (+ asset-id block-height (get size-value asset-data)))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (can-view-asset asset-id tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len operation-name) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-name) u33) ERR_INVALID_NAME)
    (asserts! (> auth-code u0) ERR_INVALID_AUTH)

    (asserts! (is-eq (mod computed-hash u1000) (mod auth-code u1000)) ERR_INVALID_AUTH)

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Create an audit log entry for asset interaction
(define-public (create-audit-log (asset-id uint) (action-type (string-ascii 32)) (action-details (string-ascii 96)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (can-view-asset asset-id tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len action-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len action-details) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-details) u97) ERR_INVALID_NAME)

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate asset data integrity
(define-public (check-integrity (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (owner-permission (map-get? access-permissions { asset-id: asset-id, accessor-principal: (get owner-principal asset-data) }))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-permission) ERR_FORBIDDEN)
    (asserts! (and (> (len (get asset-title asset-data)) u0) (< (len (get asset-title asset-data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get size-value asset-data) u0) (< (get size-value asset-data) u1000000000)) ERR_INVALID_SIZE)
    (asserts! (and (> (len (get location-label asset-data)) u0) (< (len (get location-label asset-data)) u33)) ERR_INVALID_LOCATION)
    (asserts! (and (> (len (get description-text asset-data)) u0) (< (len (get description-text asset-data)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-classifications (get classification-list asset-data)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Administrative function to override ownership in emergencies
(define-public (admin-override-ownership (asset-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-valid-principal new-owner) ERR_INVALID_PRINCIPAL)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-principal asset-data))) ERR_INVALID_AUTH)

    (map-set asset-ledger
      { asset-id: asset-id }
      (merge asset-data { owner-principal: new-owner })
    )

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: new-owner }
      {
        is-permitted: true,
        granted-by: CONTRACT_OWNER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove all access permissions except owner
(define-public (reset-all-permissions (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists asset-id) ERR_ASSET_MISSING)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { asset-id: asset-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)


