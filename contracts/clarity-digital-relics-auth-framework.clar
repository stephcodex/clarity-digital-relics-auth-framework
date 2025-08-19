;; ClarityLore Validation Hub: Digital Relic Authentication Framework
;; Comprehensive system for managing and validating digital heritage items
;; Built with advanced cryptographic verification protocols

;; =========================================================
;; Authentication Protocol Exception Management
;; =========================================================

;; System-level exception codes for operational failures
(define-constant exception-unauthorized-principal (err u300))
(define-constant exception-missing-digital-relic (err u301))
(define-constant exception-conflicting-relic-entry (err u302))
(define-constant exception-malformed-relic-identifier (err u303))
(define-constant exception-invalid-dimensional-measurement (err u304))
(define-constant exception-credential-verification-failed (err u305))
(define-constant exception-operation-access-denied (err u306))
(define-constant exception-viewing-privileges-insufficient (err u307))
(define-constant exception-taxonomic-categorization-error (err u308))

;; =========================================================
;; Primary System State Variables
;; =========================================================

;; Sequential counter for unique relic identification numbers
(define-data-var global-relic-counter uint u0)

;; System administrator principal established at deployment
(define-constant supreme-curator tx-sender)

;; =========================================================
;; Core Data Structure Definitions
;; =========================================================

;; Central registry containing all validated digital heritage items
(define-map heritage-item-vault
  { relic-identifier: uint }
  {
    item-designation: (string-ascii 64),
    custodian-principal: principal,
    dimensional-metrics: uint,
    cataloging-block-height: uint,
    descriptive-metadata: (string-ascii 128),
    taxonomic-categories: (list 10 (string-ascii 32))
  }
)

;; Registry of certified validation specialists
(define-map validation-specialist-roster
  { specialist-principal: principal }
  { operational-status: bool }
)

;; Historical record of all authentication procedures performed
(define-map authentication-history-log
  { relic-identifier: uint }
  {
    authenticity-confirmed: bool,
    validating-specialist: principal,
    validation-block-timestamp: uint,
    specialist-analysis-notes: (string-ascii 256)
  }
)

;; Access control matrix for heritage item viewing privileges
(define-map viewing-authorization-matrix
  { relic-identifier: uint, requesting-principal: principal }
  { access-authorization: bool }
)

;; =========================================================
;; Internal System Utility Functions
;; =========================================================

;; Determine whether a specified heritage item exists in the vault
(define-private (heritage-item-exists-check (relic-identifier uint))
  (is-some (map-get? heritage-item-vault { relic-identifier: relic-identifier }))
)

;; Extract dimensional measurement data for a specified heritage item
(define-private (extract-item-dimensions (relic-identifier uint))
  (default-to u0
    (get dimensional-metrics
      (map-get? heritage-item-vault { relic-identifier: relic-identifier })
    )
  )
)

;; Verify custodial ownership rights for a heritage item
(define-private (confirm-custodial-authority (relic-identifier uint) (checking-principal principal))
  (match (map-get? heritage-item-vault { relic-identifier: relic-identifier })
    heritage-data (is-eq (get custodian-principal heritage-data) checking-principal)
    false
  )
)

;; Validate taxonomic category string according to system specifications
(define-private (verify-taxonomic-category (category-string (string-ascii 32)))
  (and
    (> (len category-string) u0)
    (< (len category-string) u33)
  )
)

;; Comprehensive validation of all taxonomic categories in a collection
(define-private (verify-complete-taxonomy (category-collection (list 10 (string-ascii 32))))
  (and
    (> (len category-collection) u0)
    (<= (len category-collection) u10)
    (is-eq (len (filter verify-taxonomic-category category-collection)) (len category-collection))
  )
)

;; =========================================================
;; Heritage Item Creation and Registration Protocol
;; =========================================================

;; Primary function for registering new heritage items in the system
(define-public (catalog-new-heritage-item 
                (designation (string-ascii 64)) 
                (dimensions uint) 
                (metadata (string-ascii 128)) 
                (taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (upcoming-relic-id (+ (var-get global-relic-counter) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (> (len designation) u0) exception-malformed-relic-identifier)
    (asserts! (< (len designation) u65) exception-malformed-relic-identifier)
    (asserts! (> dimensions u0) exception-invalid-dimensional-measurement)
    (asserts! (< dimensions u1000000000) exception-invalid-dimensional-measurement)
    (asserts! (> (len metadata) u0) exception-malformed-relic-identifier)
    (asserts! (< (len metadata) u129) exception-malformed-relic-identifier)
    (asserts! (verify-complete-taxonomy taxonomy) exception-taxonomic-categorization-error)

    ;; Establish new heritage item record in vault
    (map-insert heritage-item-vault
      { relic-identifier: upcoming-relic-id }
      {
        item-designation: designation,
        custodian-principal: tx-sender,
        dimensional-metrics: dimensions,
        cataloging-block-height: block-height,
        descriptive-metadata: metadata,
        taxonomic-categories: taxonomy
      }
    )

    ;; Establish automatic viewing authorization for the custodian
    (map-insert viewing-authorization-matrix
      { relic-identifier: upcoming-relic-id, requesting-principal: tx-sender }
      { access-authorization: true }
    )

    ;; Increment global counter for next heritage item
    (var-set global-relic-counter upcoming-relic-id)

    ;; Return successful registration with new identifier
    (ok upcoming-relic-id)
  )
)

;; =========================================================
;; Heritage Item Modification and Management Functions
;; =========================================================

;; Comprehensive heritage item metadata modification function
(define-public (modify-heritage-metadata 
                (relic-identifier uint) 
                (updated-designation (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-metadata (string-ascii 128)) 
                (updated-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
    )
    ;; Verify heritage item existence and custodial privileges
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)
    (asserts! (is-eq (get custodian-principal current-heritage-data) tx-sender) exception-operation-access-denied)

    ;; Validate all modification parameters
    (asserts! (> (len updated-designation) u0) exception-malformed-relic-identifier)
    (asserts! (< (len updated-designation) u65) exception-malformed-relic-identifier)
    (asserts! (> updated-dimensions u0) exception-invalid-dimensional-measurement)
    (asserts! (< updated-dimensions u1000000000) exception-invalid-dimensional-measurement)
    (asserts! (> (len updated-metadata) u0) exception-malformed-relic-identifier)
    (asserts! (< (len updated-metadata) u129) exception-malformed-relic-identifier)
    (asserts! (verify-complete-taxonomy updated-taxonomy) exception-taxonomic-categorization-error)

    ;; Apply modifications to existing heritage item record
    (map-set heritage-item-vault
      { relic-identifier: relic-identifier }
      (merge current-heritage-data { 
        item-designation: updated-designation, 
        dimensional-metrics: updated-dimensions, 
        descriptive-metadata: updated-metadata, 
        taxonomic-categories: updated-taxonomy 
      })
    )

    (ok true)
  )
)

;; Execute custodial ownership transfer protocol
(define-public (execute-custodial-transfer (relic-identifier uint) (successor-custodian principal))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
    )
    ;; Confirm heritage item existence and current custodial authority
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)
    (asserts! (is-eq (get custodian-principal current-heritage-data) tx-sender) exception-operation-access-denied)

    ;; Transfer custodial responsibilities to successor
    (map-set heritage-item-vault
      { relic-identifier: relic-identifier }
      (merge current-heritage-data { custodian-principal: successor-custodian })
    )

    (ok true)
  )
)

;; Permanent heritage item removal from system vault
(define-public (remove-heritage-item-permanently (relic-identifier uint))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
    )
    ;; Verify existence and custodial authorization
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)
    (asserts! (is-eq (get custodian-principal current-heritage-data) tx-sender) exception-operation-access-denied)

    ;; Execute permanent removal operation
    (map-delete heritage-item-vault { relic-identifier: relic-identifier })

    (ok true)
  )
)

;; =========================================================
;; Access Control and Authorization Management
;; =========================================================

;; Terminate viewing privileges for specified principal
(define-public (terminate-viewing-privileges (relic-identifier uint) (target-principal principal))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
    )
    ;; Verify heritage item existence and custodial authority
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)
    (asserts! (is-eq (get custodian-principal current-heritage-data) tx-sender) exception-operation-access-denied)
    (asserts! (not (is-eq target-principal tx-sender)) exception-malformed-relic-identifier) ;; Custodian cannot revoke own access

    ;; Execute privilege termination
    (map-delete viewing-authorization-matrix { relic-identifier: relic-identifier, requesting-principal: target-principal })

    (ok true)
  )
)

;; Retrieve heritage item information with authorization verification
(define-public (retrieve-heritage-item-data (relic-identifier uint))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
      (authorization-status (map-get? viewing-authorization-matrix { relic-identifier: relic-identifier, requesting-principal: tx-sender }))
    )
    ;; Verify heritage item existence
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)

    ;; Comprehensive authorization verification
    (asserts! (or 
                (is-eq (get custodian-principal current-heritage-data) tx-sender)
                (is-some authorization-status)
                (and (is-some authorization-status) (get access-authorization (unwrap! authorization-status exception-viewing-privileges-insufficient)))
              ) 
              exception-viewing-privileges-insufficient)

    ;; Return heritage item data upon successful authorization
    (ok current-heritage-data)
  )
)

;; =========================================================
;; Heritage Item Validation and Authentication Framework
;; =========================================================

;; Professional authentication procedure for heritage items
(define-public (execute-professional-authentication (relic-identifier uint) (authentication-documentation (string-ascii 256)))
  (let
    (
      (current-heritage-data (unwrap! (map-get? heritage-item-vault { relic-identifier: relic-identifier }) exception-missing-digital-relic))
      (specialist-credentials (unwrap! (map-get? validation-specialist-roster { specialist-principal: tx-sender }) exception-operation-access-denied))
    )
    ;; Verify heritage item existence
    (asserts! (heritage-item-exists-check relic-identifier) exception-missing-digital-relic)

    ;; Validate specialist operational status
    (asserts! (get operational-status specialist-credentials) exception-operation-access-denied)

    (ok true)
  )
)

