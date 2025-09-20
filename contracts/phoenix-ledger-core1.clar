;; phoenix-ledger-core

;; =========================================
;; System Configuration and Global Variables
;; =========================================

;; Protocol overseer principal designation
(define-constant PROTOCOL-OVERSEER tx-sender)

;; Archive registry tracking sequential entries
(define-data-var archive-entry-sequence uint u0)

;; =========================================
;; Error Response Constants
;; =========================================

(define-constant ERR-INVALID-ENTRY-EXISTS (err u302))
(define-constant ERR-INVALID-ENTRY-ABSENT (err u301))
(define-constant ERR-INVALID-NAMING-CONVENTION (err u303))
(define-constant ERR-INVALID-SCALE-PARAMETERS (err u304))
(define-constant ERR-ACCESS-PRIVILEGE-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT-ADDRESS (err u306))
(define-constant ERR-PROTOCOL-RESTRICTED-ACTION (err u307))
(define-constant ERR-VIEWING-AUTHORIZATION-REQUIRED (err u308))

;; =========================================
;; Core Data Storage Structures
;; =========================================

;; Master archive storage mapping
(define-map master-archive-storage
  { entry-key: uint }
  {
    entry-title: (string-ascii 64),
    creator-principal: principal,
    scale-factor: uint,
    creation-block: uint,
    descriptive-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for viewing privileges
(define-map access-control-matrix
  { entry-key: uint, accessor-principal: principal }
  { viewing-granted: bool }
)

;; =========================================
;; Internal Validation and Utility Functions
;; =========================================

;; Validates existence of archive entry by key
(define-private (archive-entry-exists? (entry-key uint))
  (is-some (map-get? master-archive-storage { entry-key: entry-key }))
)

;; Verifies creator ownership of specific archive entry
(define-private (verify-creator-ownership? (entry-key uint) (creator-check principal))
  (match (map-get? master-archive-storage { entry-key: entry-key })
    entry-record (is-eq (get creator-principal entry-record) creator-check)
    false
  )
)

;; Extracts scale factor from archive entry record
(define-private (extract-scale-factor (entry-key uint))
  (default-to u0 
    (get scale-factor 
      (map-get? master-archive-storage { entry-key: entry-key })
    )
  )
)

;; Validates individual classification tag format
(define-private (validate-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates complete classification tags list structure
(define-private (validate-complete-tags-list? (tags-list (list 10 (string-ascii 32))))
  (and
    (> (len tags-list) u0)
    (<= (len tags-list) u10)
    (is-eq (len (filter validate-classification-tag? tags-list)) (len tags-list))
  )
)

;; Generic text field validation with length constraints
(define-private (validate-text-constraints (text-input (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-input) min-chars)
    (<= (len text-input) max-chars)
  )
)

;; Increments archive sequence counter and returns previous value
(define-private (increment-sequence-counter)
  (let ((previous-count (var-get archive-entry-sequence)))
    (var-set archive-entry-sequence (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new archive entry with comprehensive metadata
(define-public (create-archive-entry (entry-title (string-ascii 64)) (scale-factor uint) (descriptive-metadata (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entry-key (+ (var-get archive-entry-sequence) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len entry-title) u0) (< (len entry-title) u65)) ERR-INVALID-NAMING-CONVENTION)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) ERR-INVALID-SCALE-PARAMETERS)
    (asserts! (and (> (len descriptive-metadata) u0) (< (len descriptive-metadata) u129)) ERR-INVALID-NAMING-CONVENTION)
    (asserts! (validate-complete-tags-list? classification-tags) ERR-INVALID-NAMING-CONVENTION)

    ;; Insert comprehensive archive record
    (map-insert master-archive-storage
      { entry-key: next-entry-key }
      {
        entry-title: entry-title,
        creator-principal: tx-sender,
        scale-factor: scale-factor,
        creation-block: block-height,
        descriptive-metadata: descriptive-metadata,
        classification-tags: classification-tags
      }
    )

    ;; Establish creator access privileges
    (map-insert access-control-matrix
      { entry-key: next-entry-key, accessor-principal: tx-sender }
      { viewing-granted: true }
    )

    ;; Update global sequence tracking
    (var-set archive-entry-sequence next-entry-key)
    (ok next-entry-key)
  )
)

;; Retrieves descriptive metadata for specified archive entry
(define-public (fetch-descriptive-metadata (entry-key uint))
  (let
    (
      (entry-record (unwrap! (map-get? master-archive-storage { entry-key: entry-key }) ERR-INVALID-ENTRY-ABSENT))
    )
    (ok (get descriptive-metadata entry-record))
  )
)

;; Verifies accessor viewing privileges for archive entry
(define-public (check-accessor-privileges (entry-key uint) (accessor-principal principal))
  (let
    (
      (privilege-record (map-get? access-control-matrix { entry-key: entry-key, accessor-principal: accessor-principal }))
    )
    (ok (is-some privilege-record))
  )
)

;; Counts total classification tags assigned to entry
(define-public (enumerate-classification-tags (entry-key uint))
  (let
    (
      (entry-record (unwrap! (map-get? master-archive-storage { entry-key: entry-key }) ERR-INVALID-ENTRY-ABSENT))
    )
    (ok (len (get classification-tags entry-record)))
  )
)

;; Validates entry title against system naming conventions
(define-public (validate-title-format (entry-title (string-ascii 64)))
  (ok (and (> (len entry-title) u0) (<= (len entry-title) u64)))
)

;; Transfers creator ownership to designated new principal
(define-public (transfer-creator-ownership (entry-key uint) (new-creator-principal principal))
  (let
    (
      (entry-record (unwrap! (map-get? master-archive-storage { entry-key: entry-key }) ERR-INVALID-ENTRY-ABSENT))
    )
    (asserts! (archive-entry-exists? entry-key) ERR-INVALID-ENTRY-ABSENT)
    (asserts! (is-eq (get creator-principal entry-record) tx-sender) ERR-ACCESS-PRIVILEGE-DENIED)

    ;; Execute ownership transfer operation
    (map-set master-archive-storage
      { entry-key: entry-key }
      (merge entry-record { creator-principal: new-creator-principal })
    )
    (ok true)
  )
)

;; Comprehensive archive entry metadata modification
(define-public (update-archive-metadata (entry-key uint) (revised-title (string-ascii 64)) (revised-scale-factor uint) (revised-metadata (string-ascii 128)) (revised-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-record (unwrap! (map-get? master-archive-storage { entry-key: entry-key }) ERR-INVALID-ENTRY-ABSENT))
    )
    ;; Authorization and validation checks
    (asserts! (archive-entry-exists? entry-key) ERR-INVALID-ENTRY-ABSENT)
    (asserts! (is-eq (get creator-principal entry-record) tx-sender) ERR-ACCESS-PRIVILEGE-DENIED)
    (asserts! (and (> (len revised-title) u0) (< (len revised-title) u65)) ERR-INVALID-NAMING-CONVENTION)
    (asserts! (and (> revised-scale-factor u0) (< revised-scale-factor u1000000000)) ERR-INVALID-SCALE-PARAMETERS)
    (asserts! (and (> (len revised-metadata) u0) (< (len revised-metadata) u129)) ERR-INVALID-NAMING-CONVENTION)
    (asserts! (validate-complete-tags-list? revised-tags) ERR-INVALID-NAMING-CONVENTION)

    ;; Execute comprehensive metadata update
    (map-set master-archive-storage
      { entry-key: entry-key }
      (merge entry-record { 
        entry-title: revised-title, 
        scale-factor: revised-scale-factor, 
        descriptive-metadata: revised-metadata, 
        classification-tags: revised-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes archive entry from protocol storage
(define-public (delete-archive-entry (entry-key uint))
  (let
    (
      (entry-record (unwrap! (map-get? master-archive-storage { entry-key: entry-key }) ERR-INVALID-ENTRY-ABSENT))
    )
    (asserts! (archive-entry-exists? entry-key) ERR-INVALID-ENTRY-ABSENT)
    (asserts! (is-eq (get creator-principal entry-record) tx-sender) ERR-ACCESS-PRIVILEGE-DENIED)

    ;; Execute permanent archive entry removal
    (map-delete master-archive-storage { entry-key: entry-key })
    (ok true)
  )
)

