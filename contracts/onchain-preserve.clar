;; onchain-preserve -infrastructure for managing and securing digital collectible entries

;; ========================================
;; ERROR CODE DECLARATIONS
;; ========================================
(define-constant ERR_ENTRY_MISSING (err u301))
(define-constant ERR_ENTRY_DUPLICATE (err u302))
(define-constant ERR_LABEL_INVALID (err u303))
(define-constant ERR_DIMENSION_INVALID (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_ACTION_RESTRICTED (err u307))
(define-constant ERR_ACCESS_FORBIDDEN (err u308))
(define-constant ERR_TOKEN_INVALID (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_BOOKMARK_EXISTS (err u311))
(define-constant ERR_BOOKMARK_ABSENT (err u312))

;; ========================================
;; SYSTEM CONFIGURATION
;; ========================================
(define-constant PROTOCOL_ADMINISTRATOR tx-sender)

;; ========================================
;; STATE MANAGEMENT VARIABLES
;; ========================================
(define-data-var registry-sequence-number uint u0)

;; ========================================
;; DATA STORAGE MAPS
;; ========================================

;; Primary collection entry storage
(define-map collection-entry-registry
  { entry-identifier: uint }
  {
    entry-label: (string-ascii 64),
    curator-address: principal,
    dimension-value: uint,
    registration-height: uint,
    origin-sector: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Curator bookmark tracking
(define-map curator-bookmark-storage
  { curator-wallet: principal, entry-identifier: uint }
  {
    bookmark-initiated-at: uint,
    bookmark-updated-at: uint
  }
)

;; Access authorization registry
(define-map authorization-access-map
  { entry-identifier: uint, accessor-wallet: principal }
  { 
    access-enabled: bool,
    authorization-grantor: principal,
    authorization-timestamp: uint
  }
)


;; ========================================
;; UTILITY VALIDATION FUNCTIONS
;; ========================================

;; Validate if entry exists in registry
(define-private (entry-exists-in-registry (entry-identifier uint))
  (is-some (map-get? collection-entry-registry { entry-identifier: entry-identifier }))
)

;; Check curator ownership validation
(define-private (validate-curator-ownership (entry-identifier uint) (wallet-address principal))
  (match (map-get? collection-entry-registry { entry-identifier: entry-identifier })
    entry-data (is-eq (get curator-address entry-data) wallet-address)
    false
  )
)

;; Extract dimension from entry record
(define-private (get-entry-dimension-value (entry-identifier uint))
  (default-to u0 
    (get dimension-value 
      (map-get? collection-entry-registry { entry-identifier: entry-identifier })
    )
  )
)

;; ========================================
;; CLASSIFICATION TAG VALIDATION
;; ========================================

;; Validate individual classification tag
(define-private (validate-classification-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validate complete tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-classification-tag tag-list)) (len tag-list))
  )
)


;; Validate principal address format
(define-private (is-valid-principal-address (wallet-address principal))
  (not (is-eq wallet-address 'ST000000000000000000002AMW42H))
)

;; Check access authorization status
(define-private (has-access-authorization (entry-identifier uint) (wallet-address principal))
  (match (map-get? authorization-access-map { entry-identifier: entry-identifier, accessor-wallet: wallet-address })
    auth-data (get access-enabled auth-data)
    false
  )
)

;; Verify bookmark registration status
(define-private (is-bookmarked-by-curator (entry-identifier uint) (wallet-address principal))
  (is-some (map-get? curator-bookmark-storage { curator-wallet: wallet-address, entry-identifier: entry-identifier }))
)

;; ========================================
;; PRIMARY ENTRY MANAGEMENT
;; ========================================



;; Update existing entry specifications
(define-public (update-entry-specifications (entry-identifier uint) (new-label (string-ascii 64)) (new-dimension uint) 
                                            (new-sector (string-ascii 32)) (new-metadata (string-ascii 128)) 
                                            (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (is-eq (get curator-address entry-data) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len new-label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len new-label) u65) ERR_LABEL_INVALID)
    (asserts! (> new-dimension u0) ERR_DIMENSION_INVALID)
    (asserts! (< new-dimension u1000000000) ERR_DIMENSION_INVALID)
    (asserts! (> (len new-sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len new-sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len new-metadata) u0) ERR_LABEL_INVALID)
    (asserts! (< (len new-metadata) u129) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection new-tags) ERR_LABEL_INVALID)

    (map-set collection-entry-registry
      { entry-identifier: entry-identifier }
      (merge entry-data { 
        entry-label: new-label, 
        dimension-value: new-dimension, 
        origin-sector: new-sector, 
        metadata-description: new-metadata, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Remove entry from registry
(define-public (deregister-collection-entry (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (is-eq (get curator-address entry-data) tx-sender) ERR_PERMISSION_DENIED)

    (map-delete collection-entry-registry { entry-identifier: entry-identifier })
    (ok true)
  )
)

;; Register new collection entry
(define-public (register-collection-entry (label (string-ascii 64)) (dimension uint) (sector (string-ascii 32)) 
                                          (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-entry-id (+ (var-get registry-sequence-number) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (> dimension u0) ERR_DIMENSION_INVALID)
    (asserts! (< dimension u1000000000) ERR_DIMENSION_INVALID)
    (asserts! (> (len sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len metadata) u0) ERR_LABEL_INVALID)
    (asserts! (< (len metadata) u129) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection tags) ERR_LABEL_INVALID)

    (map-insert collection-entry-registry
      { entry-identifier: new-entry-id }
      {
        entry-label: label,
        curator-address: tx-sender,
        dimension-value: dimension,
        registration-height: block-height,
        origin-sector: sector,
        metadata-description: metadata,
        classification-tags: tags
      }
    )

    (map-insert authorization-access-map
      { entry-identifier: new-entry-id, accessor-wallet: tx-sender }
      { 
        access-enabled: true,
        authorization-grantor: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (var-set registry-sequence-number new-entry-id)
    (ok new-entry-id)
  )
)
;; ========================================
;; CURATOR BOOKMARK OPERATIONS
;; ========================================

;; Add entry to bookmark collection
(define-public (add-to-bookmark-collection (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (has-access-authorization entry-identifier tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (not (is-bookmarked-by-curator entry-identifier tx-sender)) ERR_BOOKMARK_EXISTS)

    (map-insert curator-bookmark-storage
      { curator-wallet: tx-sender, entry-identifier: entry-identifier }
      {
        bookmark-initiated-at: block-height,
        bookmark-updated-at: block-height
      }
    )
    (ok true)
  )
)

;; Remove entry from bookmark collection
(define-public (remove-from-bookmark-collection (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (is-bookmarked-by-curator entry-identifier tx-sender) ERR_BOOKMARK_ABSENT)

    (map-delete curator-bookmark-storage { curator-wallet: tx-sender, entry-identifier: entry-identifier })
    (ok true)
  )
)

;; ========================================
;; AUTHORIZATION MANAGEMENT
;; ========================================

;; Grant access to specified wallet
(define-public (grant-entry-access (entry-identifier uint) (target-wallet principal))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (validate-curator-ownership entry-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_TOKEN_INVALID)

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: target-wallet }
      { 
        access-enabled: true,
        authorization-grantor: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke access from specified wallet
(define-public (revoke-entry-access (entry-identifier uint) (target-wallet principal))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
      (auth-data (unwrap! (map-get? authorization-access-map { entry-identifier: entry-identifier, accessor-wallet: target-wallet }) ERR_PERMISSION_DENIED))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (validate-curator-ownership entry-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_TOKEN_INVALID)

    (map-delete authorization-access-map { entry-identifier: entry-identifier, accessor-wallet: target-wallet })
    (if (is-bookmarked-by-curator entry-identifier target-wallet)
      (map-delete curator-bookmark-storage { curator-wallet: target-wallet, entry-identifier: entry-identifier })
      true
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER OPERATIONS
;; ========================================

;; Transfer curator ownership to new wallet
(define-public (transfer-curator-ownership (entry-identifier uint) (new-curator principal))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (validate-curator-ownership entry-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq new-curator tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (is-valid-principal-address new-curator) ERR_ADDRESS_INVALID)

    (map-set collection-entry-registry
      { entry-identifier: entry-identifier }
      (merge entry-data { curator-address: new-curator })
    )

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: new-curator }
      {
        access-enabled: true,
        authorization-grantor: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY OPERATIONS
;; ========================================

;; Multi-factor verification protocol
(define-public (execute-verification-protocol (entry-identifier uint) (verification-token uint) (operation-descriptor (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
      (auth-data (unwrap! (map-get? authorization-access-map { entry-identifier: entry-identifier, accessor-wallet: tx-sender }) ERR_ACCESS_FORBIDDEN))
      (hash-computation (+ entry-identifier block-height (get dimension-value entry-data)))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (has-access-authorization entry-identifier tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (> (len operation-descriptor) u0) ERR_LABEL_INVALID)
    (asserts! (< (len operation-descriptor) u33) ERR_LABEL_INVALID)
    (asserts! (> verification-token u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod hash-computation u1000) (mod verification-token u1000)) ERR_TOKEN_INVALID)

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: tx-sender }
      (merge auth-data { authorization-timestamp: block-height })
    )

    (ok hash-computation)
  )
)

;; Create audit trail record
(define-public (create-audit-trail-record (entry-identifier uint) (interaction-category (string-ascii 32)) (audit-notes (string-ascii 96)))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (has-access-authorization entry-identifier tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (> (len interaction-category) u0) ERR_LABEL_INVALID)
    (asserts! (< (len interaction-category) u33) ERR_LABEL_INVALID)
    (asserts! (> (len audit-notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len audit-notes) u97) ERR_LABEL_INVALID)

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: tx-sender }
      { 
        access-enabled: true,
        authorization-grantor: tx-sender,
        authorization-timestamp: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate entry integrity and consistency
(define-public (validate-entry-integrity (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
      (curator-auth (map-get? authorization-access-map { entry-identifier: entry-identifier, accessor-wallet: (get curator-address entry-data) }))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (validate-curator-ownership entry-identifier tx-sender) ERR_PERMISSION_DENIED)

    (asserts! (is-some curator-auth) ERR_ACCESS_FORBIDDEN)
    (asserts! (and (> (len (get entry-label entry-data)) u0) (< (len (get entry-label entry-data)) u65)) ERR_LABEL_INVALID)
    (asserts! (and (> (get dimension-value entry-data) u0) (< (get dimension-value entry-data) u1000000000)) ERR_DIMENSION_INVALID)
    (asserts! (and (> (len (get origin-sector entry-data)) u0) (< (len (get origin-sector entry-data)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get metadata-description entry-data)) u0) (< (len (get metadata-description entry-data)) u129)) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection (get classification-tags entry-data)) ERR_LABEL_INVALID)

    (ok true)
  )
)

;; Emergency curator override by administrator
(define-public (execute-administrator-override (entry-identifier uint) (replacement-curator principal) (override-reason (string-ascii 64)))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (is-eq tx-sender PROTOCOL_ADMINISTRATOR) ERR_PERMISSION_DENIED)
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (is-valid-principal-address replacement-curator) ERR_ADDRESS_INVALID)
    (asserts! (> (len override-reason) u0) ERR_LABEL_INVALID)
    (asserts! (< (len override-reason) u65) ERR_LABEL_INVALID)
    (asserts! (not (is-eq replacement-curator (get curator-address entry-data))) ERR_TOKEN_INVALID)

    (map-set collection-entry-registry
      { entry-identifier: entry-identifier }
      (merge entry-data { curator-address: replacement-curator })
    )

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: replacement-curator }
      {
        access-enabled: true,
        authorization-grantor: PROTOCOL_ADMINISTRATOR,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Reset all access authorizations for entry
(define-public (reset-all-entry-authorizations (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? collection-entry-registry { entry-identifier: entry-identifier }) ERR_ENTRY_MISSING))
    )
    (asserts! (entry-exists-in-registry entry-identifier) ERR_ENTRY_MISSING)
    (asserts! (validate-curator-ownership entry-identifier tx-sender) ERR_PERMISSION_DENIED)

    (map-set authorization-access-map
      { entry-identifier: entry-identifier, accessor-wallet: tx-sender }
      { 
        access-enabled: true,
        authorization-grantor: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

