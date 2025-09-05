;; epoch-registry-protocol

;; =========================================================
;; Configuration Constants and System Administrator
;; =========================================================

;; System administrator with full protocol control
(define-constant system-administrator tx-sender)

;; =========================================================
;; System Error Response Codes
;; =========================================================

;; Operational error definitions for transaction responses
(define-constant err-invalid-format (err u415))
(define-constant err-size-constraint-violation (err u416))
(define-constant err-permission-denied (err u417))
(define-constant err-resource-not-located (err u410))
(define-constant err-entry-already-exists (err u411))
(define-constant err-name-validation-failed (err u412))
(define-constant err-admin-privileges-required (err u413))
(define-constant err-access-forbidden (err u414))
(define-constant err-data-structure-invalid (err u418))

;; =========================================================
;; Core Data Storage Maps and Variables
;; =========================================================

;; Global counter for tracking total registered heritage items
(define-data-var heritage-item-sequence uint u0)

;; Main registry for historical heritage items and their metadata
(define-map heritage-item-registry
  { heritage-id: uint }
  {
    item-designation: (string-ascii 64),
    responsible-guardian: principal,
    physical-dimensions: uint,
    registration-timestamp: uint,
    detailed-summary: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

;; Registry of certified heritage authentication specialists
(define-map certified-specialists-registry
  { specialist: principal }
  { certification-status: bool }
)

;; Historical record of all authentication activities
(define-map verification-records-ledger
  { heritage-id: uint }
  {
    authenticity-confirmed: bool,
    verifying-specialist: principal,
    verification-timestamp: uint,
    specialist-observations: (string-ascii 256)
  }
)

;; Access control system for heritage item information viewing
(define-map information-access-control
  { heritage-id: uint, requesting-party: principal }
  { access-authorized: bool }
)

;; =========================================================
;; Private Helper Functions for Data Validation
;; =========================================================

;; Returns the recorded physical dimensions of a heritage item
(define-private (get-item-dimensions (heritage-id uint))
  (default-to u0
    (get physical-dimensions
      (map-get? heritage-item-registry { heritage-id: heritage-id })
    )
  )
)

;; Validates individual category label format requirements
(define-private (validate-single-category (category-label (string-ascii 32)))
  (and
    (> (len category-label) u0)
    (< (len category-label) u33)
  )
)

;; Confirms all category labels in list meet validation criteria
(define-private (validate-category-list-integrity (category-labels (list 10 (string-ascii 32))))
  (and
    (> (len category-labels) u0)
    (<= (len category-labels) u10)
    (is-eq (len (filter validate-single-category category-labels)) (len category-labels))
  )
)

;; Checks if heritage item exists in the main registry
(define-private (heritage-item-registered (heritage-id uint))
  (is-some (map-get? heritage-item-registry { heritage-id: heritage-id }))
)

;; Verifies if caller is the designated guardian of specific heritage item
(define-private (verify-guardian-authority (heritage-id uint) (caller principal))
  (match (map-get? heritage-item-registry { heritage-id: heritage-id })
    heritage-record (is-eq (get responsible-guardian heritage-record) caller)
    false
  )
)

;; =========================================================
;; Heritage Item Registration and Management Functions
;; =========================================================

;; Register new heritage item with comprehensive metadata
(define-public (register-heritage-item 
                (designation (string-ascii 64)) 
                (dimensions uint) 
                (summary (string-ascii 128)) 
                (categories (list 10 (string-ascii 32))))
  (let
    (
      (next-heritage-id (+ (var-get heritage-item-sequence) u1))
    )
    ;; Input validation for all provided parameters
    (asserts! (> (len designation) u0) err-name-validation-failed)
    (asserts! (< (len designation) u65) err-name-validation-failed)
    (asserts! (> dimensions u0) err-size-constraint-violation)
    (asserts! (< dimensions u1000000000) err-size-constraint-violation)
    (asserts! (> (len summary) u0) err-name-validation-failed)
    (asserts! (< (len summary) u129) err-name-validation-failed)
    (asserts! (validate-category-list-integrity categories) err-invalid-format)

    ;; Create comprehensive heritage item record
    (map-insert heritage-item-registry
      { heritage-id: next-heritage-id }
      {
        item-designation: designation,
        responsible-guardian: tx-sender,
        physical-dimensions: dimensions,
        registration-timestamp: block-height,
        detailed-summary: summary,
        category-labels: categories
      }
    )

    ;; Grant automatic viewing access to item registrar
    (map-insert information-access-control
      { heritage-id: next-heritage-id, requesting-party: tx-sender }
      { access-authorized: true }
    )

    ;; Update global item counter
    (var-set heritage-item-sequence next-heritage-id)

    ;; Return newly assigned heritage identifier
    (ok next-heritage-id)
  )
)

;; =========================================================
;; Guardian Transfer and Ownership Management
;; =========================================================

;; Transfer guardianship responsibilities to new principal
(define-public (transfer-guardianship-rights (heritage-id uint) (successor-guardian principal))
  (let
    (
      (current-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
    )
    ;; Verify heritage item exists and caller has authority
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)
    (asserts! (is-eq (get responsible-guardian current-record) tx-sender) err-permission-denied)

    ;; Update guardianship record with new responsible party
    (map-set heritage-item-registry
      { heritage-id: heritage-id }
      (merge current-record { responsible-guardian: successor-guardian })
    )

    (ok true)
  )
)

;; =========================================================
;; Heritage Item Information Management
;; =========================================================

;; Modify existing heritage item documentation and metadata
(define-public (modify-heritage-documentation 
                (heritage-id uint) 
                (updated-designation (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-summary (string-ascii 128)) 
                (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
    )
    ;; Confirm heritage item existence and guardian permissions
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)
    (asserts! (is-eq (get responsible-guardian existing-record) tx-sender) err-permission-denied)

    ;; Validate all updated information parameters
    (asserts! (> (len updated-designation) u0) err-name-validation-failed)
    (asserts! (< (len updated-designation) u65) err-name-validation-failed)
    (asserts! (> updated-dimensions u0) err-size-constraint-violation)
    (asserts! (< updated-dimensions u1000000000) err-size-constraint-violation)
    (asserts! (> (len updated-summary) u0) err-name-validation-failed)
    (asserts! (< (len updated-summary) u129) err-name-validation-failed)
    (asserts! (validate-category-list-integrity updated-categories) err-invalid-format)

    ;; Apply comprehensive updates to heritage record
    (map-set heritage-item-registry
      { heritage-id: heritage-id }
      (merge existing-record { 
        item-designation: updated-designation, 
        physical-dimensions: updated-dimensions, 
        detailed-summary: updated-summary, 
        category-labels: updated-categories 
      })
    )

    (ok true)
  )
)

;; =========================================================
;; Heritage Item Removal and Archival
;; =========================================================

;; Remove heritage item completely from active registry
(define-public (archive-heritage-item (heritage-id uint))
  (let
    (
      (target-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
    )
    ;; Verify item exists and guardian has removal authority
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)
    (asserts! (is-eq (get responsible-guardian target-record) tx-sender) err-permission-denied)

    ;; Execute permanent removal from registry
    (map-delete heritage-item-registry { heritage-id: heritage-id })

    (ok true)
  )
)

;; =========================================================
;; Information Access Control Management
;; =========================================================

;; Remove viewing privileges from specified principal
(define-public (revoke-information-access (heritage-id uint) (target-viewer principal))
  (let
    (
      (registry-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
    )
    ;; Validate heritage item existence and guardian authority
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)
    (asserts! (is-eq (get responsible-guardian registry-record) tx-sender) err-permission-denied)
    (asserts! (not (is-eq target-viewer tx-sender)) err-name-validation-failed)

    ;; Remove access permissions from control system
    (map-delete information-access-control { heritage-id: heritage-id, requesting-party: target-viewer })

    (ok true)
  )
)

;; =========================================================
;; Heritage Information Retrieval System
;; =========================================================

;; Retrieve complete heritage item information with access validation
(define-public (retrieve-heritage-information (heritage-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
      (access-permissions (map-get? information-access-control { heritage-id: heritage-id, requesting-party: tx-sender }))
    )
    ;; Confirm heritage item exists in registry
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)

    ;; Comprehensive access authorization verification
    (asserts! (or 
                (is-eq (get responsible-guardian registry-record) tx-sender)
                (is-some access-permissions)
                (and (is-some access-permissions) (get access-authorized (unwrap! access-permissions err-access-forbidden)))
              ) 
              err-access-forbidden)

    ;; Return complete heritage item documentation
    (ok registry-record)
  )
)

;; =========================================================
;; Professional Authentication System
;; =========================================================

;; Conduct professional authentication of heritage item authenticity
(define-public (conduct-authenticity-verification (heritage-id uint) (professional-notes (string-ascii 256)))
  (let
    (
      (registry-record (unwrap! (map-get? heritage-item-registry { heritage-id: heritage-id }) err-resource-not-located))
      (specialist-credentials (unwrap! (map-get? certified-specialists-registry { specialist: tx-sender }) err-permission-denied))
    )
    ;; Verify heritage item documentation exists
    (asserts! (heritage-item-registered heritage-id) err-resource-not-located)

    ;; Confirm specialist certification status
    (asserts! (get certification-status specialist-credentials) err-permission-denied)

    (ok true)
  )
)

