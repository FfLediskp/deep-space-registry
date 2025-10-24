;; deep-space-registry-node

;; ========================================
;; DATA STRUCTURES
;; ========================================

;; Primary storage for celestial objects
(define-map celestial-object-vault
  { object-id: uint }
  {
    object-name: (string-ascii 64),
    custodian: principal,
    mass-value: uint,
    block-registered: uint,
    region-identifier: (string-ascii 32),
    metadata-info: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Tracking system for custodian interests
(define-map custodian-tracking-map
  { custodian: principal, object-id: uint }
  {
    tracked-at-block: uint,
    last-update-block: uint
  }
)

;; Access control for viewing permissions
(define-map viewer-permission-map
  { object-id: uint, viewer: principal }
  { 
    has-permission: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)


;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_OBJECT_MISSING (err u301))
(define-constant ERR_OBJECT_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_REGION (err u306))
(define-constant ERR_NOT_AVAILABLE (err u307))
(define-constant ERR_NO_VIEW_RIGHTS (err u308))
(define-constant ERR_INVALID_CREDENTIALS (err u309))
(define-constant ERR_INVALID_ADDRESS (err u310))
(define-constant ERR_ALREADY_TRACKED (err u311))
(define-constant ERR_TRACKING_EMPTY (err u312))

;; ========================================
;; ADMINISTRATIVE CONFIGURATION
;; ========================================
(define-constant PROTOCOL_ADMIN tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var object-sequence-counter uint u0)

;; ========================================
;; VALIDATION HELPER FUNCTIONS
;; ========================================

;; Check if mass value is within acceptable range
(define-private (is-mass-valid (mass uint))
  (and (> mass u0) (< mass u1000000000))
)

;; Verify if object exists in vault
(define-private (does-object-exist (object-id uint))
  (is-some (map-get? celestial-object-vault { object-id: object-id }))
)

;; Confirm custodian ownership
(define-private (is-custodian (object-id uint) (custodian principal))
  (match (map-get? celestial-object-vault { object-id: object-id })
    object-data (is-eq (get custodian object-data) custodian)
    false
  )
)

;; Validate principal address legitimacy
(define-private (is-valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Verify viewing permissions
(define-private (has-view-access (object-id uint) (viewer principal))
  (match (map-get? viewer-permission-map { object-id: object-id, viewer: viewer })
    permission-data (get has-permission permission-data)
    false
  )
)

;; Check if object is being tracked
(define-private (is-tracked-by (object-id uint) (custodian principal))
  (is-some (map-get? custodian-tracking-map { custodian: custodian, object-id: object-id }))
)

;; Retrieve object mass value
(define-private (get-object-mass (object-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? celestial-object-vault { object-id: object-id })
    )
  )
)

;; ========================================
;; TAG VALIDATION SYSTEM
;; ========================================

;; Validate single classification tag
(define-private (is-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate entire tag collection
(define-private (are-tags-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid tags)) (len tags))
  )
)

;; ========================================
;; CORE OBJECT MANAGEMENT FUNCTIONS
;; ========================================

;; Register new celestial object
(define-public (create-celestial-object (name (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                        (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-object-id (+ (var-get object-sequence-counter) u1))
    )
    ;; Input validation checks
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (is-mass-valid mass) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid tags) ERR_INVALID_NAME)

    ;; Store object data
    (map-insert celestial-object-vault
      { object-id: new-object-id }
      {
        object-name: name,
        custodian: tx-sender,
        mass-value: mass,
        block-registered: block-height,
        region-identifier: region,
        metadata-info: metadata,
        classification-tags: tags
      }
    )

    ;; Grant viewing permission to creator
    (map-insert viewer-permission-map
      { object-id: new-object-id, viewer: tx-sender }
      { 
        has-permission: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set object-sequence-counter new-object-id)
    (ok new-object-id)
  )
)

;; Update existing object properties
(define-public (update-object-properties (object-id uint) (name (string-ascii 64)) (mass uint) 
                                         (region (string-ascii 32)) (metadata (string-ascii 128)) 
                                         (tags (list 10 (string-ascii 32))))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Verify permissions and validate input
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-eq (get custodian object-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (is-mass-valid mass) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid tags) ERR_INVALID_NAME)

    ;; Update object record
    (map-set celestial-object-vault
      { object-id: object-id }
      (merge object-data { 
        object-name: name, 
        mass-value: mass, 
        region-identifier: region, 
        metadata-info: metadata, 
        classification-tags: tags 
      })
    )
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER OPERATIONS
;; ========================================

;; Transfer custodianship to new principal
(define-public (transfer-custodianship (object-id uint) (new-custodian principal))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Validate transfer conditions
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-custodian object-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_INVALID_CREDENTIALS)
    (asserts! (is-valid-principal new-custodian) ERR_INVALID_ADDRESS)

    ;; Execute transfer
    (map-set celestial-object-vault
      { object-id: object-id }
      (merge object-data { custodian: new-custodian })
    )

    ;; Grant viewing rights to new custodian
    (map-set viewer-permission-map
      { object-id: object-id, viewer: new-custodian }
      {
        has-permission: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Administrative override for custodian transfer
(define-public (admin-transfer-custodianship (object-id uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Validate admin privileges
    (asserts! (is-eq tx-sender PROTOCOL_ADMIN) ERR_UNAUTHORIZED)
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-valid-principal new-custodian) ERR_INVALID_ADDRESS)
    (asserts! (> (len reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-custodian (get custodian object-data))) ERR_INVALID_CREDENTIALS)

    ;; Execute administrative transfer
    (map-set celestial-object-vault
      { object-id: object-id }
      (merge object-data { custodian: new-custodian })
    )

    ;; Grant viewing rights to new custodian
    (map-set viewer-permission-map
      { object-id: object-id, viewer: new-custodian }
      {
        has-permission: true,
        granted-by: PROTOCOL_ADMIN,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY AND VERIFICATION OPERATIONS
;; ========================================

;; Multi-factor authentication for sensitive operations
(define-public (verify-multi-factor (object-id uint) (token uint) (operation (string-ascii 32)))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
      (permission-data (unwrap! (map-get? viewer-permission-map { object-id: object-id, viewer: tx-sender }) ERR_NO_VIEW_RIGHTS))
      (hash-value (+ object-id block-height (get mass-value object-data)))
    )
    ;; Validate operation parameters
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (has-view-access object-id tx-sender) ERR_NO_VIEW_RIGHTS)
    (asserts! (> (len operation) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation) u33) ERR_INVALID_NAME)
    (asserts! (> token u0) ERR_INVALID_CREDENTIALS)

    ;; Verify token against computed hash
    (asserts! (is-eq (mod hash-value u1000) (mod token u1000)) ERR_INVALID_CREDENTIALS)

    ;; Update access timestamp
    (map-set viewer-permission-map
      { object-id: object-id, viewer: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok hash-value)
  )
)

;; Create audit log entry
(define-public (log-audit-entry (object-id uint) (action-type (string-ascii 32)) (audit-data (string-ascii 96)))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Validate audit parameters
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (has-view-access object-id tx-sender) ERR_NO_VIEW_RIGHTS)
    (asserts! (> (len action-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len audit-data) u0) ERR_INVALID_NAME)
    (asserts! (< (len audit-data) u97) ERR_INVALID_NAME)

    ;; Record audit entry
    (map-set viewer-permission-map
      { object-id: object-id, viewer: tx-sender }
      { 
        has-permission: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Verify object data integrity
(define-public (check-object-integrity (object-id uint))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
      (custodian-permission (map-get? viewer-permission-map { object-id: object-id, viewer: (get custodian object-data) }))
    )
    ;; Validate caller permissions
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-custodian object-id tx-sender) ERR_UNAUTHORIZED)

    ;; Perform integrity checks
    (asserts! (is-some custodian-permission) ERR_NO_VIEW_RIGHTS)
    (asserts! (and (> (len (get object-name object-data)) u0) (< (len (get object-name object-data)) u65)) ERR_INVALID_NAME)
    (asserts! (is-mass-valid (get mass-value object-data)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get region-identifier object-data)) u0) (< (len (get region-identifier object-data)) u33)) ERR_INVALID_REGION)
    (asserts! (and (> (len (get metadata-info object-data)) u0) (< (len (get metadata-info object-data)) u129)) ERR_INVALID_NAME)
    (asserts! (are-tags-valid (get classification-tags object-data)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; ========================================
;; TRACKING SYSTEM FUNCTIONS
;; ========================================

;; Add object to tracking list
(define-public (add-to-tracking (object-id uint))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Validate tracking conditions
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (has-view-access object-id tx-sender) ERR_NO_VIEW_RIGHTS)
    (asserts! (not (is-tracked-by object-id tx-sender)) ERR_ALREADY_TRACKED)

    ;; Add to tracking system
    (map-insert custodian-tracking-map
      { custodian: tx-sender, object-id: object-id }
      {
        tracked-at-block: block-height,
        last-update-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PERMISSION MANAGEMENT FUNCTIONS
;; ========================================

;; Grant viewing permission to principal
(define-public (grant-view-permission (object-id uint) (viewer principal))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
    )
    ;; Validate grant conditions
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-custodian object-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_CREDENTIALS)

    ;; Grant permission
    (map-set viewer-permission-map
      { object-id: object-id, viewer: viewer }
      { 
        has-permission: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewing permission from principal
(define-public (revoke-view-permission (object-id uint) (viewer principal))
  (let
    (
      (object-data (unwrap! (map-get? celestial-object-vault { object-id: object-id }) ERR_OBJECT_MISSING))
      (permission-data (unwrap! (map-get? viewer-permission-map { object-id: object-id, viewer: viewer }) ERR_UNAUTHORIZED))
    )
    ;; Validate revocation conditions
    (asserts! (does-object-exist object-id) ERR_OBJECT_MISSING)
    (asserts! (is-custodian object-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_CREDENTIALS)

    ;; Remove permission
    (map-delete viewer-permission-map { object-id: object-id, viewer: viewer })

    ;; Remove from tracking if tracked
    (if (is-tracked-by object-id viewer)
      (map-delete custodian-tracking-map { custodian: viewer, object-id: object-id })
      true
    )
    (ok true)
  )
)

