;; solstice-archivist-protocol
;; Comprehensive asset tracking with multi-tier authorization framework

;; ========================================
;; ERROR CONSTANTS
;; ========================================

(define-constant ERR_WEIGHT_INVALID (err u404))
(define-constant ERR_BAD_PRINCIPAL (err u410))
(define-constant ERR_NO_VIEW_ACCESS (err u408))
(define-constant ERR_BAD_ID (err u403))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_UNAUTHORIZED (err u407))
(define-constant ERR_BAD_LOCATION (err u406))
(define-constant ERR_NO_PERMISSION (err u405))
(define-constant ERR_NOT_FAVORITED (err u412))
(define-constant ERR_FAVORITE_EXISTS (err u411))
(define-constant ERR_BAD_TOKEN (err u409))

;; ========================================
;; ADMIN AUTHORITY
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)

;; ========================================
;; COUNTER VARIABLES
;; ========================================

(define-data-var total-items-registered uint u0)

;; ========================================
;; CORE DATA STRUCTURES
;; ========================================

(define-map access-permissions
  { item: uint, viewer: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

(define-map custodian-favorites
  { owner: principal, item: uint }
  {
    added-block: uint,
    last-updated-block: uint
  }
)

(define-map celestial-items
  { item-id: uint }
  {
    item-name: (string-ascii 64),
    custodian: principal,
    mass-grams: uint,
    recorded-at-block: uint,
    source-location: (string-ascii 32),
    description-text: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; VALIDATION HELPERS
;; ========================================

(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? celestial-items { item-id: item-id })
    )
  )
)

(define-private (is-favorite (item-id uint) (user principal))
  (is-some (map-get? custodian-favorites { owner: user, item: item-id }))
)

(define-private (has-view-access (item-id uint) (user principal))
  (match (map-get? access-permissions { item: item-id, viewer: user })
    permission (get can-view permission)
    false
  )
)

(define-private (valid-principal (user principal))
  (not (is-eq user 'ST000000000000000000002AMW42H))
)

(define-private (is-item-custodian (item-id uint) (user principal))
  (match (map-get? celestial-items { item-id: item-id })
    record (is-eq (get custodian record) user)
    false
  )
)

(define-private (item-is-registered (item-id uint))
  (is-some (map-get? celestial-items { item-id: item-id }))
)

;; ========================================
;; CLASSIFICATION VALIDATORS
;; ========================================

(define-private (all-labels-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter single-label-valid labels)) (len labels))
  )
)

(define-private (single-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; ========================================
;; OWNERSHIP MODIFICATION
;; ========================================

(define-public (transfer-custodianship (item-id uint) (new-custodian principal))
  (let
    (
      (existing-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-custodian item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_TOKEN)
    (asserts! (valid-principal new-custodian) ERR_BAD_PRINCIPAL)

    (map-set celestial-items
      { item-id: item-id }
      (merge existing-item { custodian: new-custodian })
    )

    (map-set access-permissions
      { item: item-id, viewer: new-custodian }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PERMISSION GRANT OPERATIONS
;; ========================================

(define-public (revoke-view-access (item-id uint) (recipient principal))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-record (unwrap! (map-get? access-permissions { item: item-id, viewer: recipient }) ERR_NO_PERMISSION))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-custodian item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_BAD_TOKEN)

    (map-delete access-permissions { item: item-id, viewer: recipient })

    (if (is-favorite item-id recipient)
      (map-delete custodian-favorites { owner: recipient, item: item-id })
      true
    )
    (ok true)
  )
)

(define-public (grant-view-access (item-id uint) (recipient principal))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-custodian item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item: item-id, viewer: recipient }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; BOOKMARK SYSTEM
;; ========================================

(define-public (remove-from-favorites (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-favorite item-id tx-sender) ERR_NOT_FAVORITED)

    (map-delete custodian-favorites { owner: tx-sender, item: item-id })
    (ok true)
  )
)

(define-public (add-to-favorites (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (not (is-favorite item-id tx-sender)) ERR_FAVORITE_EXISTS)

    (map-insert custodian-favorites
      { owner: tx-sender, item: item-id }
      {
        added-block: block-height,
        last-updated-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ASSET LIFECYCLE MANAGEMENT
;; ========================================

(define-public (delete-item (item-id uint))
  (let
    (
      (item-to-delete (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get custodian item-to-delete) tx-sender) ERR_NO_PERMISSION)

    (map-delete celestial-items { item-id: item-id })
    (ok true)
  )
)

(define-public (update-item-details (item-id uint) (new-name (string-ascii 64)) (new-mass uint) 
                                     (new-location (string-ascii 32)) (new-description (string-ascii 128)) 
                                     (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (existing-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get custodian existing-item) tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len new-name) u0) ERR_BAD_ID)
    (asserts! (< (len new-name) u65) ERR_BAD_ID)
    (asserts! (> new-mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< new-mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len new-location) u0) ERR_BAD_LOCATION)
    (asserts! (< (len new-location) u33) ERR_BAD_LOCATION)
    (asserts! (> (len new-description) u0) ERR_BAD_ID)
    (asserts! (< (len new-description) u129) ERR_BAD_ID)
    (asserts! (all-labels-valid new-labels) ERR_BAD_ID)

    (map-set celestial-items
      { item-id: item-id }
      (merge existing-item { 
        item-name: new-name, 
        mass-grams: new-mass, 
        source-location: new-location, 
        description-text: new-description, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

(define-public (register-new-item (name (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                   (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get total-items-registered) u1))
    )
    (asserts! (> (len name) u0) ERR_BAD_ID)
    (asserts! (< (len name) u65) ERR_BAD_ID)
    (asserts! (> mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len location) u0) ERR_BAD_LOCATION)
    (asserts! (< (len location) u33) ERR_BAD_LOCATION)
    (asserts! (> (len description) u0) ERR_BAD_ID)
    (asserts! (< (len description) u129) ERR_BAD_ID)
    (asserts! (all-labels-valid labels) ERR_BAD_ID)

    (map-insert celestial-items
      { item-id: new-id }
      {
        item-name: name,
        custodian: tx-sender,
        mass-grams: mass,
        recorded-at-block: block-height,
        source-location: location,
        description-text: description,
        classification-labels: labels
      }
    )

    (map-insert access-permissions
      { item: new-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set total-items-registered new-id)
    (ok new-id)
  )
)

;; ========================================
;; PRIVILEGED OPERATIONS
;; ========================================

(define-public (purge-all-access-permissions (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-custodian item-id tx-sender) ERR_NO_PERMISSION)

    (map-set access-permissions
      { item: item-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (emergency-custodian-change (item-id uint) (emergency-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NO_PERMISSION)
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (valid-principal emergency-custodian) ERR_BAD_PRINCIPAL)
    (asserts! (> (len reason) u0) ERR_BAD_ID)
    (asserts! (< (len reason) u65) ERR_BAD_ID)
    (asserts! (not (is-eq emergency-custodian (get custodian target-item))) ERR_BAD_TOKEN)

    (map-set celestial-items
      { item-id: item-id }
      (merge target-item { custodian: emergency-custodian })
    )

    (map-set access-permissions
      { item: item-id, viewer: emergency-custodian }
      {
        can-view: true,
        granted-by: CONTRACT_OWNER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; VERIFICATION MECHANISMS
;; ========================================

(define-public (verify-item-integrity (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
      (custodian-permission (map-get? access-permissions { item: item-id, viewer: (get custodian target-item) }))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-custodian item-id tx-sender) ERR_NO_PERMISSION)

    (asserts! (is-some custodian-permission) ERR_NO_VIEW_ACCESS)
    (asserts! (and (> (len (get item-name target-item)) u0) (< (len (get item-name target-item)) u65)) ERR_BAD_ID)
    (asserts! (and (> (get mass-grams target-item) u0) (< (get mass-grams target-item) u1000000000)) ERR_WEIGHT_INVALID)
    (asserts! (and (> (len (get source-location target-item)) u0) (< (len (get source-location target-item)) u33)) ERR_BAD_LOCATION)
    (asserts! (and (> (len (get description-text target-item)) u0) (< (len (get description-text target-item)) u129)) ERR_BAD_ID)
    (asserts! (all-labels-valid (get classification-labels target-item)) ERR_BAD_ID)

    (ok true)
  )
)

(define-public (create-audit-record (item-id uint) (action-type (string-ascii 32)) (action-details (string-ascii 96)))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (> (len action-type) u0) ERR_BAD_ID)
    (asserts! (< (len action-type) u33) ERR_BAD_ID)
    (asserts! (> (len action-details) u0) ERR_BAD_ID)
    (asserts! (< (len action-details) u97) ERR_BAD_ID)

    (map-set access-permissions
      { item: item-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; CRYPTOGRAPHIC VALIDATION
;; ========================================

(define-public (perform-security-check (item-id uint) (verification-code uint) (operation-name (string-ascii 32)))
  (let
    (
      (target-item (unwrap! (map-get? celestial-items { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { item: item-id, viewer: tx-sender }) ERR_NO_VIEW_ACCESS))
      (computed-hash (+ item-id block-height (get mass-grams target-item)))
    )
    (asserts! (item-is-registered item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (> (len operation-name) u0) ERR_BAD_ID)
    (asserts! (< (len operation-name) u33) ERR_BAD_ID)
    (asserts! (> verification-code u0) ERR_BAD_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item: item-id, viewer: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

