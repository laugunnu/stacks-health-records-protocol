;; symptom-catalog-blockchain
;; Error code definitions for validation failures
(define-constant ERR_UNAUTHORIZED_ACTION (err u400))
(define-constant ERR_RESOURCE_NOT_FOUND (err u401))
(define-constant ERR_RESOURCE_ALREADY_EXISTS (err u402))
(define-constant ERR_PARAMETER_OUT_OF_RANGE (err u403))
(define-constant ERR_VALUE_OUT_OF_BOUNDS (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_INVALID_PRACTITIONER (err u406))
(define-constant ERR_INVALID_TAG_FORMAT (err u407))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u408))

;; Contract deployer principal stored as immutable constant
(define-constant protocol-administrator tx-sender)

;; Global counter tracking total number of stored records
(define-data-var total-record-count uint u0)

;; Storage map for individual health record entries
(define-map health-records
  { record-id: uint }
  {
    patient-identity: (string-ascii 64),
    authorized-physician: principal,
    data-magnitude: uint,
    creation-block: uint,
    medical-findings: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control map tracking permissions per record
(define-map access-permissions
  { record-id: uint, accessor-address: principal }
  { has-access: bool }
)

;; Public function to modify existing health record data
(define-public (update-health-record 
  (record-id uint)
  (new-patient-identity (string-ascii 64))
  (new-data-magnitude uint)
  (new-medical-findings (string-ascii 128))
  (new-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_RESOURCE_NOT_FOUND))
    )
    (asserts! (record-exists? record-id) ERR_RESOURCE_NOT_FOUND)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len new-patient-identity) u0) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (< (len new-patient-identity) u65) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (> new-data-magnitude u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (< new-data-magnitude u1000000000) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (> (len new-medical-findings) u0) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (< (len new-medical-findings) u129) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (validate-tag-list new-classification-tags) ERR_INVALID_TAG_FORMAT)

    (map-set health-records
      { record-id: record-id }
      (merge existing-record { 
        patient-identity: new-patient-identity, 
        data-magnitude: new-data-magnitude, 
        medical-findings: new-medical-findings, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Public function to transfer record ownership between physicians
(define-public (transfer-record-ownership (record-id uint) (new-physician-address principal))
  (let
    (
      (current-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_RESOURCE_NOT_FOUND))
    )
    (asserts! (record-exists? record-id) ERR_RESOURCE_NOT_FOUND)
    (asserts! (is-eq (get authorized-physician current-record) tx-sender) ERR_ACCESS_DENIED)

    (map-set health-records
      { record-id: record-id }
      (merge current-record { authorized-physician: new-physician-address })
    )
    (ok true)
  )
)

;; Public function to grant access permissions to specified user
(define-public (grant-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RESOURCE_NOT_FOUND))
    )
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)


;; Internal helper to verify record existence in storage
(define-private (record-exists? (record-id uint))
  (is-some (map-get? health-records { record-id: record-id }))
)

;; Internal helper to extract data magnitude with safe default
(define-private (get-record-magnitude (record-id uint))
  (default-to u0
    (get data-magnitude
      (map-get? health-records { record-id: record-id })
    )
  )
)

;; Validation function for individual tag string format
(define-private (valid-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validation function for complete tag list structure
(define-private (validate-tag-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-tag-format? tags)) (len tags))
  )
)

;; Accumulator function for counting physician-owned records
(define-private (count-physician-records (record-id uint) (current-count uint))
  (match (map-get? health-records { record-id: record-id })
    record-data
      (if (is-eq (get authorized-physician record-data) tx-sender)
        (+ current-count u1)
        current-count
      )
    current-count
  )
)

;; Public function to create new health record entry
(define-public (create-health-record 
  (patient-identity (string-ascii 64))
  (data-magnitude uint)
  (medical-findings (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-record-count) u1))
    )
    (asserts! (> (len patient-identity) u0) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (< (len patient-identity) u65) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (> data-magnitude u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (< data-magnitude u1000000000) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (> (len medical-findings) u0) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (< (len medical-findings) u129) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (validate-tag-list classification-tags) ERR_INVALID_TAG_FORMAT)

    (map-insert health-records
      { record-id: new-record-id }
      {
        patient-identity: patient-identity,
        authorized-physician: tx-sender,
        data-magnitude: data-magnitude,
        creation-block: block-height,
        medical-findings: medical-findings,
        classification-tags: classification-tags
      }
    )

    (map-insert access-permissions
      { record-id: new-record-id, accessor-address: tx-sender }
      { has-access: true }
    )

    (var-set total-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Public function to revoke access permissions from specified user
(define-public (remove-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RESOURCE_NOT_FOUND))
    )
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)

;; Public function to validate physician authority across multiple records
(define-public (validate-physician-authority 
  (physician-address principal) 
  (record-ids (list 10 uint))
  (minimum-records uint)
)
  (let
    (
      (authority-count (fold count-physician-records record-ids u0))
      (total-checked (len record-ids))
    )
    (asserts! (> (len record-ids) u0) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (<= (len record-ids) u10) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (> minimum-records u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (<= minimum-records (len record-ids)) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (or
      (is-eq tx-sender physician-address)
      (is-eq tx-sender protocol-administrator)
    ) ERR_ACCESS_DENIED)
    (asserts! (>= authority-count minimum-records) ERR_INVALID_PRACTITIONER)

    (ok {
      physician: physician-address,
      authorized-records: authority-count,
      total-records-checked: total-checked,
      authority-percentage: (/ (* authority-count u100) total-checked),
      validation-block: block-height
    })
  )
)

;; Public function to verify record integrity against expected values
(define-public (verify-record-integrity (record-id uint) (expected-magnitude uint) (expected-physician principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RESOURCE_NOT_FOUND))
      (actual-magnitude (get data-magnitude record-data))
      (actual-physician (get authorized-physician record-data))
      (creation-height (get creation-block record-data))
    )
    (asserts! (record-exists? record-id) ERR_RESOURCE_NOT_FOUND)
    (asserts! (> expected-magnitude u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (< expected-magnitude u1000000000) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (is-eq actual-magnitude expected-magnitude) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (is-eq actual-physician expected-physician) ERR_INVALID_PRACTITIONER)
    (asserts! (>= creation-height u1) ERR_PARAMETER_OUT_OF_RANGE)
    (asserts! (or 
      (is-eq tx-sender actual-physician)
      (is-some (map-get? access-permissions { record-id: record-id, accessor-address: tx-sender }))
    ) ERR_ACCESS_DENIED)

    (ok {
      verified: true,
      magnitude: actual-magnitude,
      physician: actual-physician,
      creation-block: creation-height
    })
  )
)

