;; CryptoReliquary: Digital Heritage Preservation Platform

;; =========================================================
;; Section 1: System Constants and Error Definitions
;; =========================================================

;; Administrative operation error constants
(define-constant error-unauthorized-operation (err u300))
(define-constant error-reliquary-item-missing (err u301))
(define-constant error-duplicate-reliquary-entry (err u302))
(define-constant error-invalid-reliquary-name (err u303))
(define-constant error-invalid-reliquary-dimensions (err u304))
(define-constant error-credentials-verification-failed (err u305))
(define-constant error-operation-not-permitted (err u306))
(define-constant error-viewing-restrictions-active (err u307))
(define-constant error-categorization-parameters-invalid (err u308))

;; =========================================================
;; Section 2: Primary Data Storage Variables
;; =========================================================

;; Global counter for tracking reliquary items
(define-data-var reliquary-item-counter uint u0)

;; Platform administrator automatically assigned to contract deployer
(define-constant platform-administrator tx-sender)

;; =========================================================
;; Section 3: Data Structure Maps
;; =========================================================

;; Central storage for all registered reliquary items
(define-map heritage-collection
  { collection-id: uint }
  {
    heritage-name: (string-ascii 64),
    heritage-curator: principal,
    heritage-dimensions: uint,
    creation-block: uint,
    heritage-summary: (string-ascii 128),
    heritage-categories: (list 10 (string-ascii 32))
  }
)

;; Directory of certified verification specialists
(define-map specialist-registry
  { specialist: principal }
  { certification-active: bool }
)

;; Comprehensive verification history ledger
(define-map verification-records
  { collection-id: uint }
  {
    verification-status: bool,
    verified-by-specialist: principal,
    verification-block: uint,
    specialist-commentary: (string-ascii 256)
  }
)

;; Access control matrix for viewing privileges
(define-map viewing-privileges
  { collection-id: uint, authorized-viewer: principal }
  { access-authorized: bool }
)

;; =========================================================
;; Section 4: Internal Validation Functions
;; =========================================================

;; Check existence of reliquary item in collection
(define-private (collection-item-exists? (collection-id uint))
  (is-some (map-get? heritage-collection { collection-id: collection-id }))
)

;; Retrieve dimensional measurements of heritage item
(define-private (get-heritage-dimensions (collection-id uint))
  (default-to u0
    (get heritage-dimensions
      (map-get? heritage-collection { collection-id: collection-id })
    )
  )
)

;; Validate curator ownership of specific heritage item
(define-private (confirm-heritage-ownership (collection-id uint) (curator principal))
  (match (map-get? heritage-collection { collection-id: collection-id })
    heritage-record (is-eq (get heritage-curator heritage-record) curator)
    false
  )
)

;; Ensure category meets platform requirements
(define-private (verify-category-format (category (string-ascii 32)))
  (and
    (> (len category) u0)
    (< (len category) u33)
  )
)

;; Validate complete category list structure
(define-private (verify-category-list-format (categories (list 10 (string-ascii 32))))
  (and
    (> (len categories) u0)
    (<= (len categories) u10)
    (is-eq (len (filter verify-category-format categories)) (len categories))
  )
)

;; =========================================================
;; Section 5: Heritage Registration Operations
;; =========================================================

;; Create new heritage item registration
(define-public (create-heritage-entry 
                (name (string-ascii 64)) 
                (dimensions uint) 
                (summary (string-ascii 128)) 
                (categories (list 10 (string-ascii 32))))
  (let
    (
      (new-collection-id (+ (var-get reliquary-item-counter) u1))
    )
    ;; Input parameter validation checks
    (asserts! (> (len name) u0) error-invalid-reliquary-name)
    (asserts! (< (len name) u65) error-invalid-reliquary-name)
    (asserts! (> dimensions u0) error-invalid-reliquary-dimensions)
    (asserts! (< dimensions u1000000000) error-invalid-reliquary-dimensions)
    (asserts! (> (len summary) u0) error-invalid-reliquary-name)
    (asserts! (< (len summary) u129) error-invalid-reliquary-name)
    (asserts! (verify-category-list-format categories) error-categorization-parameters-invalid)

    ;; Insert new heritage record into collection
    (map-insert heritage-collection
      { collection-id: new-collection-id }
      {
        heritage-name: name,
        heritage-curator: tx-sender,
        heritage-dimensions: dimensions,
        creation-block: block-height,
        heritage-summary: summary,
        heritage-categories: categories
      }
    )

    ;; Establish automatic viewing rights for curator
    (map-insert viewing-privileges
      { collection-id: new-collection-id, authorized-viewer: tx-sender }
      { access-authorized: true }
    )

    ;; Increment global counter
    (var-set reliquary-item-counter new-collection-id)

    ;; Return newly assigned collection identifier
    (ok new-collection-id)
  )
)

;; =========================================================
;; Section 6: Heritage Management Operations
;; =========================================================

;; Update existing heritage item information
(define-public (modify-heritage-record 
                (collection-id uint) 
                (updated-name (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-summary (string-ascii 128)) 
                (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
    )
    ;; Verify collection exists and ownership
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)
    (asserts! (is-eq (get heritage-curator heritage-record) tx-sender) error-operation-not-permitted)

    ;; Validate updated information parameters
    (asserts! (> (len updated-name) u0) error-invalid-reliquary-name)
    (asserts! (< (len updated-name) u65) error-invalid-reliquary-name)
    (asserts! (> updated-dimensions u0) error-invalid-reliquary-dimensions)
    (asserts! (< updated-dimensions u1000000000) error-invalid-reliquary-dimensions)
    (asserts! (> (len updated-summary) u0) error-invalid-reliquary-name)
    (asserts! (< (len updated-summary) u129) error-invalid-reliquary-name)
    (asserts! (verify-category-list-format updated-categories) error-categorization-parameters-invalid)

    ;; Apply updates to heritage record
    (map-set heritage-collection
      { collection-id: collection-id }
      (merge heritage-record { 
        heritage-name: updated-name, 
        heritage-dimensions: updated-dimensions, 
        heritage-summary: updated-summary, 
        heritage-categories: updated-categories 
      })
    )

    (ok true)
  )
)

;; =========================================================
;; Section 7: Ownership Transfer Operations
;; =========================================================

;; Transfer heritage item to new curator
(define-public (transfer-heritage-custody (collection-id uint) (new-curator principal))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
    )
    ;; Confirm collection exists and current ownership
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)
    (asserts! (is-eq (get heritage-curator heritage-record) tx-sender) error-operation-not-permitted)

    ;; Execute ownership transfer
    (map-set heritage-collection
      { collection-id: collection-id }
      (merge heritage-record { heritage-curator: new-curator })
    )

    (ok true)
  )
)

;; Remove heritage item from collection permanently
(define-public (remove-heritage-item (collection-id uint))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
    )
    ;; Validate collection existence and curator authority
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)
    (asserts! (is-eq (get heritage-curator heritage-record) tx-sender) error-operation-not-permitted)

    ;; Execute permanent removal
    (map-delete heritage-collection { collection-id: collection-id })

    (ok true)
  )
)

;; =========================================================
;; Section 8: Access Control Management
;; =========================================================

;; Withdraw viewing privileges from specific user
(define-public (withdraw-viewing-access (collection-id uint) (viewer principal))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
    )
    ;; Verify collection exists and curator authority
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)
    (asserts! (is-eq (get heritage-curator heritage-record) tx-sender) error-operation-not-permitted)
    (asserts! (not (is-eq viewer tx-sender)) error-invalid-reliquary-name) ;; Curator cannot revoke own access

    ;; Remove viewer privileges
    (map-delete viewing-privileges { collection-id: collection-id, authorized-viewer: viewer })

    (ok true)
  )
)

;; =========================================================
;; Section 9: Heritage Viewing Operations
;; =========================================================

;; Access heritage item details with proper authorization
(define-public (access-heritage-details (collection-id uint))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
      (access-privileges (map-get? viewing-privileges { collection-id: collection-id, authorized-viewer: tx-sender }))
    )
    ;; Verify collection existence
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)

    ;; Confirm viewing authorization
    (asserts! (or 
                (is-eq (get heritage-curator heritage-record) tx-sender)
                (is-some access-privileges)
                (and (is-some access-privileges) (get access-authorized (unwrap! access-privileges error-viewing-restrictions-active)))
              ) 
              error-viewing-restrictions-active)

    ;; Provide heritage record if authorized
    (ok heritage-record)
  )
)

;; =========================================================
;; Section 10: Verification System Operations
;; =========================================================

;; Process heritage item verification by certified specialist
(define-public (process-heritage-verification (collection-id uint) (verification-notes (string-ascii 256)))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
      (specialist-credentials (unwrap! (map-get? specialist-registry { specialist: tx-sender }) error-operation-not-permitted))
    )
    ;; Confirm collection exists
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)

    ;; Validate specialist certification
    (asserts! (get certification-active specialist-credentials) error-operation-not-permitted)

    (ok true)
  )
)

;; =========================================================
;; Section 11: Administrative Functions
;; =========================================================

;; Grant viewing access to specific user for heritage item
(define-public (grant-heritage-access (collection-id uint) (new-viewer principal))
  (let
    (
      (heritage-record (unwrap! (map-get? heritage-collection { collection-id: collection-id }) error-reliquary-item-missing))
    )
    ;; Verify collection exists and curator authority
    (asserts! (collection-item-exists? collection-id) error-reliquary-item-missing)
    (asserts! (is-eq (get heritage-curator heritage-record) tx-sender) error-operation-not-permitted)

    (ok true)
  )
)


