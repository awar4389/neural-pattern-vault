;; Neural Pattern Registry - Brain/AI themed
;; Provides comprehensive asset management including metadata validation, ownership controls, and access permissions
;; Implements strict validation protocols for asset properties and maintains immutable audit trails

;; Error code definitions for operation status tracking
(define-constant ERR-VAULT-ENTRY-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-VAULT-ENTRY (err u302))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u308))
(define-constant ERR-INVALID-ASSET-TITLE (err u303))
(define-constant ERR-INVALID-SIZE-PARAMETERS (err u304))
(define-constant ERR-VERIFICATION-FAILURE (err u305))
(define-constant ERR-INVALID-TARGET-PRINCIPAL (err u306))

;; System administrator designation
(define-constant VAULT-CONTROLLER tx-sender)

;; Asset registry counter for unique identification
(define-data-var total-registered-assets uint u0)

;; Core asset registration mapping structure
(define-map digital-vault-entries
  { asset-uuid: uint }
  {
    asset-title: (string-ascii 64),
    current-custodian: principal,
    size-parameters: uint,
    creation-timestamp: uint,
    detailed-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for stakeholder permissions
(define-map stakeholder-access-control
  { asset-uuid: uint, authorized-party: principal }
  { permission-status: bool }
)

;; Asset existence verification helper
(define-private (check-asset-registration-status (asset-uuid uint))
  (is-some (map-get? digital-vault-entries { asset-uuid: asset-uuid }))
)

;; Ownership authentication helper
(define-private (authenticate-asset-custodian (asset-uuid uint) (claiming-principal principal))
  (match (map-get? digital-vault-entries { asset-uuid: asset-uuid })
    vault-entry (is-eq (get current-custodian vault-entry) claiming-principal)
    false
  )
)

;; Classification tag validation system
(define-private (verify-tag-collection-integrity (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter verify-individual-tag-format tag-collection)) (len tag-collection))
  )
)

;; Individual classification tag format checker
(define-private (verify-individual-tag-format (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; String length boundary validation utility
(define-private (check-string-length-compliance (text-content (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-content) min-chars)
    (<= (len text-content) max-chars)
  )
)

;; Registry counter increment operation
(define-private (increment-asset-registry-counter)
  (let ((current-registry-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ current-registry-count u1))
    (ok current-registry-count)
  )
)

;; Size parameter extraction utility
(define-private (get-asset-size-specification (asset-uuid uint))
  (default-to u0 
    (get size-parameters 
      (map-get? digital-vault-entries { asset-uuid: asset-uuid })
    )
  )
)

;; Primary asset registration endpoint
(define-public (register-digital-asset (asset-title (string-ascii 64)) (size-parameters uint) (detailed-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (assigned-uuid (+ (var-get total-registered-assets) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-ASSET-TITLE)
    (asserts! (and (> size-parameters u0) (< size-parameters u1000000000)) ERR-INVALID-SIZE-PARAMETERS)
    (asserts! (and (> (len detailed-description) u0) (< (len detailed-description) u129)) ERR-INVALID-ASSET-TITLE)
    (asserts! (verify-tag-collection-integrity classification-tags) ERR-INVALID-ASSET-TITLE)

    ;; Vault entry creation process
    (map-insert digital-vault-entries
      { asset-uuid: assigned-uuid }
      {
        asset-title: asset-title,
        current-custodian: tx-sender,
        size-parameters: size-parameters,
        creation-timestamp: block-height,
        detailed-description: detailed-description,
        classification-tags: classification-tags
      }
    )

    ;; Permission initialization for asset creator
    (map-insert stakeholder-access-control
      { asset-uuid: assigned-uuid, authorized-party: tx-sender }
      { permission-status: true }
    )

    ;; Update global asset counter
    (var-set total-registered-assets assigned-uuid)
    (ok assigned-uuid)
  )
)

;; Asset description retrieval service
(define-public (fetch-asset-description (asset-uuid uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-vault-entries { asset-uuid: asset-uuid }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (get detailed-description vault-entry))
  )
)

;; Stakeholder permission verification service
(define-public (check-stakeholder-authorization (asset-uuid uint) (target-stakeholder principal))
  (let
    (
      (access-record (map-get? stakeholder-access-control { asset-uuid: asset-uuid, authorized-party: target-stakeholder }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag count service
(define-public (get-classification-tag-count (asset-uuid uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-vault-entries { asset-uuid: asset-uuid }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-entry)))
  )
)

;; Asset title format validation service
(define-public (verify-asset-title-compliance (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Custodianship transfer operation
(define-public (execute-custodianship-transfer (asset-uuid uint) (designated-successor principal))
  (let
    (
      (current-vault-entry (unwrap! (map-get? digital-vault-entries { asset-uuid: asset-uuid }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (check-asset-registration-status asset-uuid) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get current-custodian current-vault-entry) tx-sender) ERR-VERIFICATION-FAILURE)

    ;; Execute ownership transfer in vault records
    (map-set digital-vault-entries
      { asset-uuid: asset-uuid }
      (merge current-vault-entry { current-custodian: designated-successor })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata modification service
(define-public (modify-asset-specifications (asset-uuid uint) (updated-title (string-ascii 64)) (updated-size uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-vault-entry (unwrap! (map-get? digital-vault-entries { asset-uuid: asset-uuid }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (check-asset-registration-status asset-uuid) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get current-custodian existing-vault-entry) tx-sender) ERR-VERIFICATION-FAILURE)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-ASSET-TITLE)
    (asserts! (and (> updated-size u0) (< updated-size u1000000000)) ERR-INVALID-SIZE-PARAMETERS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-ASSET-TITLE)
    (asserts! (verify-tag-collection-integrity updated-tags) ERR-INVALID-ASSET-TITLE)

    ;; Apply comprehensive metadata updates
    (map-set digital-vault-entries
      { asset-uuid: asset-uuid }
      (merge existing-vault-entry { 
        asset-title: updated-title, 
        size-parameters: updated-size, 
        detailed-description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset deregistration and removal service
(define-public (remove-vault-asset (asset-uuid uint))
  (let
    (
      (target-vault-entry (unwrap! (map-get? digital-vault-entries { asset-uuid: asset-uuid }) ERR-VAULT-ENTRY-NOT-FOUND))
    )
    (asserts! (check-asset-registration-status asset-uuid) ERR-VAULT-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get current-custodian target-vault-entry) tx-sender) ERR-VERIFICATION-FAILURE)

    ;; Execute asset removal from vault registry
    (map-delete digital-vault-entries { asset-uuid: asset-uuid })
    (ok true)
  )
)

