;; detached-object-chronicle
;; ========================================
;; STRUCTURED MAP CONFIGURATIONS
;; ========================================

(define-map registry-entries
  { entry-identifier: uint }
  {
    designation: (string-ascii 64),
    controller-principal: principal,
    weight-measurement: uint,
    initialization-block: uint,
    origin-coordinates: (string-ascii 32),
    supplementary-info: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

(define-map principal-favorites
  { favorite-owner: principal, favorited-entry: uint }
  {
    initialization-block: uint,
    modification-block: uint
  }
)

(define-map authorization-registry
  { entry-ref: uint, authorized-principal: principal }
  {
    permission-active: bool,
    permission-issuer: principal,
    issuance-block: uint
  }
)

;; ========================================
;; SYSTEM CONSTANTS AND ERROR DEFINITIONS
;; ========================================

(define-constant DEPLOYER_PRINCIPAL tx-sender)

;; ========================================
;; PERSISTENT DATA LAYER DEFINITIONS
;; ========================================

(define-data-var registry-counter uint u0)

(define-constant ERROR_ENTRY_NOT_FOUND (err u401))
(define-constant ERROR_ALREADY_REGISTERED (err u402)) 
(define-constant ERROR_INVALID_DESIGNATION (err u403))
(define-constant ERROR_MASS_OUT_OF_RANGE (err u404))
(define-constant ERROR_ACCESS_DENIED (err u405))
(define-constant ERROR_LOCATION_MALFORMED (err u406))
(define-constant ERROR_UNAUTHORIZED_ACTION (err u407))
(define-constant ERROR_VISIBILITY_RESTRICTED (err u408))
(define-constant ERROR_TOKEN_VERIFICATION_FAILED (err u409))
(define-constant ERROR_PRINCIPAL_VALIDATION_FAILED (err u410))
(define-constant ERROR_FAVORITE_ALREADY_EXISTS (err u411))
(define-constant ERROR_FAVORITE_NOT_FOUND (err u412))

;; ========================================
;; VALIDATION HELPER FUNCTIONS
;; ========================================

(define-private (verify-entry-existence (identifier uint))
  (is-some (map-get? registry-entries { entry-identifier: identifier }))
)

(define-private (confirm-controller-authority (identifier uint) (candidate-principal principal))
  (match (map-get? registry-entries { entry-identifier: identifier })
    entry-data (is-eq (get controller-principal entry-data) candidate-principal)
    false
  )
)

(define-private (validate-principal-address (target-principal principal))
  (not (is-eq target-principal 'ST000000000000000000002AMW42H))
)

(define-private (verify-authorization-status (identifier uint) (requesting-principal principal))
  (match (map-get? authorization-registry { entry-ref: identifier, authorized-principal: requesting-principal })
    auth-data (get permission-active auth-data)
    false
  )
)

(define-private (confirm-favorite-existence (identifier uint) (owner-principal principal))
  (is-some (map-get? principal-favorites { favorite-owner: owner-principal, favorited-entry: identifier }))
)

(define-private (extract-entry-mass (identifier uint))
  (default-to u0 
    (get weight-measurement 
      (map-get? registry-entries { entry-identifier: identifier })
    )
  )
)

;; ========================================
;; TAG VALIDATION SUBSYSTEM
;; ========================================

(define-private (validate-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; ========================================
;; PRIMARY REGISTRATION OPERATIONS
;; ========================================

(define-public (establish-registry-entry (designation (string-ascii 64)) (mass uint) (coordinates (string-ascii 32)) 
                                   (info (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-identifier (+ (var-get registry-counter) u1))
    )
    (asserts! (> (len designation) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len designation) u65) ERROR_INVALID_DESIGNATION)
    (asserts! (> mass u0) ERROR_MASS_OUT_OF_RANGE)
    (asserts! (< mass u1000000000) ERROR_MASS_OUT_OF_RANGE)
    (asserts! (> (len coordinates) u0) ERROR_LOCATION_MALFORMED)
    (asserts! (< (len coordinates) u33) ERROR_LOCATION_MALFORMED)
    (asserts! (> (len info) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len info) u129) ERROR_INVALID_DESIGNATION)
    (asserts! (validate-tag-collection tags) ERROR_INVALID_DESIGNATION)

    (map-insert registry-entries
      { entry-identifier: next-identifier }
      {
        designation: designation,
        controller-principal: tx-sender,
        weight-measurement: mass,
        initialization-block: block-height,
        origin-coordinates: coordinates,
        supplementary-info: info,
        category-tags: tags
      }
    )

    (map-insert authorization-registry
      { entry-ref: next-identifier, authorized-principal: tx-sender }
      { 
        permission-active: true,
        permission-issuer: tx-sender,
        issuance-block: block-height
      }
    )
    (var-set registry-counter next-identifier)
    (ok next-identifier)
  )
)

(define-public (modify-entry-properties (identifier uint) (updated-designation (string-ascii 64)) (updated-mass uint) 
                                      (updated-coordinates (string-ascii 32)) (updated-info (string-ascii 128)) 
                                      (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-data (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal current-data) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> (len updated-designation) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len updated-designation) u65) ERROR_INVALID_DESIGNATION)
    (asserts! (> updated-mass u0) ERROR_MASS_OUT_OF_RANGE)
    (asserts! (< updated-mass u1000000000) ERROR_MASS_OUT_OF_RANGE)
    (asserts! (> (len updated-coordinates) u0) ERROR_LOCATION_MALFORMED)
    (asserts! (< (len updated-coordinates) u33) ERROR_LOCATION_MALFORMED)
    (asserts! (> (len updated-info) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len updated-info) u129) ERROR_INVALID_DESIGNATION)
    (asserts! (validate-tag-collection updated-tags) ERROR_INVALID_DESIGNATION)

    (map-set registry-entries
      { entry-identifier: identifier }
      (merge current-data { 
        designation: updated-designation, 
        weight-measurement: updated-mass, 
        origin-coordinates: updated-coordinates, 
        supplementary-info: updated-info, 
        category-tags: updated-tags 
      })
    )
    (ok true)
  )
)

(define-public (remove-registry-entry (identifier uint))
  (let
    (
      (target-entry (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal target-entry) tx-sender) ERROR_ACCESS_DENIED)

    (map-delete registry-entries { entry-identifier: identifier })
    (ok true)
  )
)

;; ========================================
;; CONTROLLER TRANSFER MECHANISM
;; ========================================

(define-public (reassign-controller (identifier uint) (successor-principal principal))
  (let
    (
      (current-data (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-controller-authority identifier tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq successor-principal tx-sender)) ERROR_TOKEN_VERIFICATION_FAILED)
    (asserts! (validate-principal-address successor-principal) ERROR_PRINCIPAL_VALIDATION_FAILED)

    (map-set registry-entries
      { entry-identifier: identifier }
      (merge current-data { controller-principal: successor-principal })
    )

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: successor-principal }
      {
        permission-active: true,
        permission-issuer: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; FAVORITE MANAGEMENT SYSTEM
;; ========================================

(define-public (register-favorite (identifier uint))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-authorization-status identifier tx-sender) ERROR_VISIBILITY_RESTRICTED)
    (asserts! (not (confirm-favorite-existence identifier tx-sender)) ERROR_FAVORITE_ALREADY_EXISTS)

    (map-insert principal-favorites
      { favorite-owner: tx-sender, favorited-entry: identifier }
      {
        initialization-block: block-height,
        modification-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (deregister-favorite (identifier uint))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-favorite-existence identifier tx-sender) ERROR_FAVORITE_NOT_FOUND)

    (map-delete principal-favorites { favorite-owner: tx-sender, favorited-entry: identifier })
    (ok true)
  )
)

(define-read-only (query-favorite-status (identifier uint))
  (ok (confirm-favorite-existence identifier tx-sender))
)

;; ========================================
;; AUTHORIZATION CONTROL INTERFACE
;; ========================================

(define-public (issue-viewing-authorization (identifier uint) (beneficiary principal))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-controller-authority identifier tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERROR_TOKEN_VERIFICATION_FAILED)

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: beneficiary }
      { 
        permission-active: true,
        permission-issuer: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (withdraw-viewing-authorization (identifier uint) (revoked-principal principal))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
      (auth-validation (unwrap! (map-get? authorization-registry { entry-ref: identifier, authorized-principal: revoked-principal }) ERROR_ACCESS_DENIED))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-controller-authority identifier tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq revoked-principal tx-sender)) ERROR_TOKEN_VERIFICATION_FAILED)

    (map-delete authorization-registry { entry-ref: identifier, authorized-principal: revoked-principal })
    (if (confirm-favorite-existence identifier revoked-principal)
      (map-delete principal-favorites { favorite-owner: revoked-principal, favorited-entry: identifier })
      true
    )
    (ok true)
  )
)

(define-read-only (query-authorization-status (identifier uint) (querying-principal principal))
  (ok (verify-authorization-status identifier querying-principal))
)

;; ========================================
;; ADVANCED VERIFICATION PROTOCOLS
;; ========================================

(define-public (authenticate-access-token (identifier uint) (verification-value uint) (action-descriptor (string-ascii 32)))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
      (auth-validation (unwrap! (map-get? authorization-registry { entry-ref: identifier, authorized-principal: tx-sender }) ERROR_VISIBILITY_RESTRICTED))
      (hash-computation (+ identifier block-height (get weight-measurement validation-check)))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-authorization-status identifier tx-sender) ERROR_VISIBILITY_RESTRICTED)
    (asserts! (> (len action-descriptor) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len action-descriptor) u33) ERROR_INVALID_DESIGNATION)
    (asserts! (> verification-value u0) ERROR_TOKEN_VERIFICATION_FAILED)

    (asserts! (is-eq (mod hash-computation u1000) (mod verification-value u1000)) ERROR_TOKEN_VERIFICATION_FAILED)

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: tx-sender }
      (merge auth-validation { issuance-block: block-height })
    )

    (ok hash-computation)
  )
)

(define-public (record-activity-event (identifier uint) (activity-classification (string-ascii 32)) (activity-metadata (string-ascii 96)))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-authorization-status identifier tx-sender) ERROR_VISIBILITY_RESTRICTED)
    (asserts! (> (len activity-classification) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len activity-classification) u33) ERROR_INVALID_DESIGNATION)
    (asserts! (> (len activity-metadata) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len activity-metadata) u97) ERROR_INVALID_DESIGNATION)

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: tx-sender }
      { 
        permission-active: true,
        permission-issuer: tx-sender,
        issuance-block: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (execute-integrity-validation (identifier uint))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
      (controller-auth (map-get? authorization-registry { entry-ref: identifier, authorized-principal: (get controller-principal validation-check) }))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-controller-authority identifier tx-sender) ERROR_ACCESS_DENIED)

    (asserts! (is-some controller-auth) ERROR_VISIBILITY_RESTRICTED)
    (asserts! (and (> (len (get designation validation-check)) u0) (< (len (get designation validation-check)) u65)) ERROR_INVALID_DESIGNATION)
    (asserts! (and (> (get weight-measurement validation-check) u0) (< (get weight-measurement validation-check) u1000000000)) ERROR_MASS_OUT_OF_RANGE)
    (asserts! (and (> (len (get origin-coordinates validation-check)) u0) (< (len (get origin-coordinates validation-check)) u33)) ERROR_LOCATION_MALFORMED)
    (asserts! (and (> (len (get supplementary-info validation-check)) u0) (< (len (get supplementary-info validation-check)) u129)) ERROR_INVALID_DESIGNATION)
    (asserts! (validate-tag-collection (get category-tags validation-check)) ERROR_INVALID_DESIGNATION)

    (ok true)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE CAPABILITIES
;; ========================================

(define-public (administrative-controller-override (identifier uint) (replacement-principal principal) (justification (string-ascii 64)))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender DEPLOYER_PRINCIPAL) ERROR_ACCESS_DENIED)
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (validate-principal-address replacement-principal) ERROR_PRINCIPAL_VALIDATION_FAILED)
    (asserts! (> (len justification) u0) ERROR_INVALID_DESIGNATION)
    (asserts! (< (len justification) u65) ERROR_INVALID_DESIGNATION)
    (asserts! (not (is-eq replacement-principal (get controller-principal validation-check))) ERROR_TOKEN_VERIFICATION_FAILED)

    (map-set registry-entries
      { entry-identifier: identifier }
      (merge validation-check { controller-principal: replacement-principal })
    )

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: replacement-principal }
      {
        permission-active: true,
        permission-issuer: DEPLOYER_PRINCIPAL,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (reset-authorization-table (identifier uint))
  (let
    (
      (validation-check (unwrap! (map-get? registry-entries { entry-identifier: identifier }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (verify-entry-existence identifier) ERROR_ENTRY_NOT_FOUND)
    (asserts! (confirm-controller-authority identifier tx-sender) ERROR_ACCESS_DENIED)

    (map-set authorization-registry
      { entry-ref: identifier, authorized-principal: tx-sender }
      { 
        permission-active: true,
        permission-issuer: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

