;; oscillation-diagnosis-core - References rhythmic monitoring and central health tracking


;; Operation failure codes
(define-constant ERR_INSUFFICIENT_RIGHTS (err u408))
(define-constant ERR_INVALID_LABEL (err u407))
(define-constant ERR_UNAUTHORIZED_PRACTITIONER (err u406))
(define-constant ERR_FORBIDDEN (err u405))
(define-constant ERR_INVALID_VALUE (err u404))
(define-constant ERR_INVALID_SIZE (err u403))
(define-constant ERR_DUPLICATE_ENTRY (err u402))
(define-constant ERR_ENTRY_NOT_FOUND (err u401))
(define-constant ERR_ADMIN_ONLY (err u400))

;; Contract deployer authority
(define-constant system-controller tx-sender)

;; Sequence tracker for record generation
(define-data-var entry-index-counter uint u0)

;; Access authorization mapping structure
(define-map entry-permissions
  { entry-identifier: uint, requesting-principal: principal }
  { granted: bool }
)

;; Core repository for clinical observation records
(define-map biodata-entries
  { entry-identifier: uint }
  {
    subject-identity: (string-ascii 64),
    responsible-practitioner: principal,
    value-metric: uint,
    registered-height: uint,
    observation-notes: (string-ascii 128),
    label-collection: (list 10 (string-ascii 32))
  }
)

;; Validation routine for tag format compliance
(define-private (label-format-valid? (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Extraction mechanism for numeric measurement data
(define-private (extract-value-metric (entry-identifier uint))
  (default-to u0
    (get value-metric
      (map-get? biodata-entries { entry-identifier: entry-identifier })
    )
  )
)

;; Record existence verification utility
(define-private (entry-is-registered? (entry-identifier uint))
  (is-some (map-get? biodata-entries { entry-identifier: entry-identifier }))
)

;; Accumulator function for ownership statistics
(define-private (tally-practitioner-entries (entry-identifier uint) (running-total uint))
  (match (map-get? biodata-entries { entry-identifier: entry-identifier })
    entry-details
      (if (is-eq (get responsible-practitioner entry-details) tx-sender)
        (+ running-total u1)
        running-total
      )
    running-total
  )
)

;; Tag collection integrity validator
(define-private (validate-label-collection (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter label-format-valid? labels)) (len labels))
  )
)

;; Cross-record ownership verification protocol
(define-public (verify-practitioner-control 
  (practitioner-principal principal) 
  (entry-identifier-list (list 10 uint))
  (minimum-threshold uint)
)
  (let
    (
      (control-count (fold tally-practitioner-entries entry-identifier-list u0))
      (entries-examined (len entry-identifier-list))
    )
    (asserts! (> (len entry-identifier-list) u0) ERR_INVALID_SIZE)
    (asserts! (<= (len entry-identifier-list) u10) ERR_INVALID_SIZE)
    (asserts! (> minimum-threshold u0) ERR_INVALID_VALUE)
    (asserts! (<= minimum-threshold (len entry-identifier-list)) ERR_INVALID_VALUE)

    (asserts! (or
      (is-eq tx-sender practitioner-principal)
      (is-eq tx-sender system-controller)
    ) ERR_FORBIDDEN)

    (asserts! (>= control-count minimum-threshold) ERR_UNAUTHORIZED_PRACTITIONER)

    (ok {
      physician: practitioner-principal,
      authorized-records: control-count,
      total-records-checked: entries-examined,
      authority-percentage: (/ (* control-count u100) entries-examined),
      validation-block: block-height
    })
  )
)

;; Authenticity verification and access control enforcement
(define-public (confirm-entry-authenticity (entry-identifier uint) (anticipated-value-metric uint) (anticipated-practitioner principal))
  (let
    (
      (entry-details (unwrap! (map-get? biodata-entries { entry-identifier: entry-identifier }) ERR_ENTRY_NOT_FOUND))
      (actual-value-metric (get value-metric entry-details))
      (actual-practitioner (get responsible-practitioner entry-details))
      (registered-height (get registered-height entry-details))
    )
    (asserts! (entry-is-registered? entry-identifier) ERR_ENTRY_NOT_FOUND)
    (asserts! (> anticipated-value-metric u0) ERR_INVALID_VALUE)
    (asserts! (< anticipated-value-metric u1000000000) ERR_INVALID_VALUE)

    (asserts! (is-eq actual-value-metric anticipated-value-metric) ERR_INVALID_VALUE)
    (asserts! (is-eq actual-practitioner anticipated-practitioner) ERR_UNAUTHORIZED_PRACTITIONER)
    (asserts! (>= registered-height u1) ERR_INVALID_SIZE)

    (asserts! (or 
      (is-eq tx-sender actual-practitioner)
      (is-some (map-get? entry-permissions { entry-identifier: entry-identifier, requesting-principal: tx-sender }))
    ) ERR_FORBIDDEN)

    (ok {
      verified: true,
      magnitude: actual-value-metric,
      physician: actual-practitioner,
      creation-block: registered-height
    })
  )
)

;; Permission revocation mechanism for access control
(define-public (revoke-entry-access (entry-identifier uint) (target-principal principal))
  (let
    (
      (entry-details (unwrap! (map-get? biodata-entries { entry-identifier: entry-identifier }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq (get responsible-practitioner entry-details) tx-sender) ERR_FORBIDDEN)

    (ok true)
  )
)

;; Permission granting mechanism for delegated access
(define-public (establish-entry-access (entry-identifier uint) (recipient-principal principal))
  (let
    (
      (entry-details (unwrap! (map-get? biodata-entries { entry-identifier: entry-identifier }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq (get responsible-practitioner entry-details) tx-sender) ERR_FORBIDDEN)

    (ok true)
  )
)

;; Ownership transfer protocol for record stewardship
(define-public (reassign-practitioner-responsibility (entry-identifier uint) (successor-practitioner-principal principal))
  (let
    (
      (existing-entry (unwrap! (map-get? biodata-entries { entry-identifier: entry-identifier }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-registered? entry-identifier) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get responsible-practitioner existing-entry) tx-sender) ERR_FORBIDDEN)

    (map-set biodata-entries
      { entry-identifier: entry-identifier }
      (merge existing-entry { responsible-practitioner: successor-practitioner-principal })
    )
    (ok true)
  )
)

;; Record modification interface with validation enforcement
(define-public (modify-biodata-entry 
  (entry-identifier uint)
  (updated-subject-identity (string-ascii 64))
  (updated-value-metric uint)
  (updated-observation-notes (string-ascii 128))
  (updated-label-collection (list 10 (string-ascii 32)))
)
  (let
    (
      (current-entry (unwrap! (map-get? biodata-entries { entry-identifier: entry-identifier }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-registered? entry-identifier) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get responsible-practitioner current-entry) tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len updated-subject-identity) u0) ERR_INVALID_SIZE)
    (asserts! (< (len updated-subject-identity) u65) ERR_INVALID_SIZE)
    (asserts! (> updated-value-metric u0) ERR_INVALID_VALUE)
    (asserts! (< updated-value-metric u1000000000) ERR_INVALID_VALUE)
    (asserts! (> (len updated-observation-notes) u0) ERR_INVALID_SIZE)
    (asserts! (< (len updated-observation-notes) u129) ERR_INVALID_SIZE)
    (asserts! (validate-label-collection updated-label-collection) ERR_INVALID_LABEL)

    (map-set biodata-entries
      { entry-identifier: entry-identifier }
      (merge current-entry { 
        subject-identity: updated-subject-identity, 
        value-metric: updated-value-metric, 
        observation-notes: updated-observation-notes, 
        label-collection: updated-label-collection 
      })
    )
    (ok true)
  )
)

;; Primary record creation endpoint with comprehensive validation
(define-public (register-biodata-entry 
  (subject-identity (string-ascii 64))
  (value-metric uint)
  (observation-notes (string-ascii 128))
  (label-collection (list 10 (string-ascii 32)))
)
  (let
    (
      (next-entry-identifier (+ (var-get entry-index-counter) u1))
    )
    (asserts! (> (len subject-identity) u0) ERR_INVALID_SIZE)
    (asserts! (< (len subject-identity) u65) ERR_INVALID_SIZE)
    (asserts! (> value-metric u0) ERR_INVALID_VALUE)
    (asserts! (< value-metric u1000000000) ERR_INVALID_VALUE)
    (asserts! (> (len observation-notes) u0) ERR_INVALID_SIZE)
    (asserts! (< (len observation-notes) u129) ERR_INVALID_SIZE)
    (asserts! (validate-label-collection label-collection) ERR_INVALID_LABEL)

    (map-insert biodata-entries
      { entry-identifier: next-entry-identifier }
      {
        subject-identity: subject-identity,
        responsible-practitioner: tx-sender,
        value-metric: value-metric,
        registered-height: block-height,
        observation-notes: observation-notes,
        label-collection: label-collection
      }
    )

    (map-insert entry-permissions
      { entry-identifier: next-entry-identifier, requesting-principal: tx-sender }
      { granted: true }
    )

    (var-set entry-index-counter next-entry-identifier)
    (ok next-entry-identifier)
  )
)

