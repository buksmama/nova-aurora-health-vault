;; nova-aurora-health-chronicle
;; A decentralized medical record management system

;; Contract deployer maintains administrative control
(define-constant contract-owner tx-sender)

;; System error response definitions
(define-constant ERR_OWNER_ONLY (err u300))
(define-constant ERR_RECORD_NOT_FOUND (err u301)) 
(define-constant ERR_RECORD_EXISTS (err u302))
(define-constant ERR_INVALID_FORMAT (err u303))
(define-constant ERR_SIZE_EXCEEDED (err u304))
(define-constant ERR_AUTH_FAILED (err u305))
(define-constant ERR_UNKNOWN_PROVIDER (err u306))
(define-constant ERR_INVALID_CLASSIFICATION (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))

;; Global record tracking variable
(define-data-var total-records uint u0)

;; Core medical record storage mapping
(define-map medical-vault-entries
  { entry-id: uint }
  {
    patient-code: (string-ascii 64),
    physician-principal: principal,
    data-size: uint,
    created-at: uint,
    medical-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for vault entries
(define-map vault-permissions
  { entry-id: uint, accessor: principal }
  { granted: bool }
)

;; Tag validation helper function
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Collection validation for classification tags
(define-private (validate-tag-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag tags)) (len tags))
  )
)

;; Check if medical record exists in vault
(define-private (record-exists (entry-id uint))
  (is-some (map-get? medical-vault-entries { entry-id: entry-id }))
)

;; Verify physician ownership of record
(define-private (physician-owns-record (entry-id uint) (physician principal))
  (match (map-get? medical-vault-entries { entry-id: entry-id })
    record-data (is-eq (get physician-principal record-data) physician)
    false
  )
)

;; Extract data size from vault entry
(define-private (get-entry-size (entry-id uint))
  (default-to u0
    (get data-size
      (map-get? medical-vault-entries { entry-id: entry-id })
    )
  )
)

;; Primary function to create new medical vault entry
(define-public (create-vault-entry 
  (patient-code (string-ascii 64))
  (data-size uint)
  (medical-notes (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-entry-id (+ (var-get total-records) u1))
    )
    ;; Comprehensive input validation
    (asserts! (> (len patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> data-size u0) ERR_SIZE_EXCEEDED)
    (asserts! (< data-size u1000000000) ERR_SIZE_EXCEEDED)
    (asserts! (> (len medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (validate-tag-list classification-tags) ERR_INVALID_CLASSIFICATION)

    ;; Store new medical record in vault
    (map-insert medical-vault-entries
      { entry-id: new-entry-id }
      {
        patient-code: patient-code,
        physician-principal: tx-sender,
        data-size: data-size,
        created-at: block-height,
        medical-notes: medical-notes,
        classification-tags: classification-tags
      }
    )

    ;; Grant access to creating physician
    (map-insert vault-permissions
      { entry-id: new-entry-id, accessor: tx-sender }
      { granted: true }
    )

    ;; Update global record counter
    (var-set total-records new-entry-id)
    (ok new-entry-id)
  )
)

;; Function to transfer record ownership
(define-public (transfer-record-ownership (entry-id uint) (new-physician principal))
  (let
    (
      (current-record (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate ownership and record existence
    (asserts! (record-exists entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get physician-principal current-record) tx-sender) ERR_AUTH_FAILED)

    ;; Update physician assignment
    (map-set medical-vault-entries
      { entry-id: entry-id }
      (merge current-record { physician-principal: new-physician })
    )
    (ok true)
  )
)

;; Function to retrieve record classification tags
(define-public (get-record-tags (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get classification-tags record-data))
  )
)

;; Function to get assigned physician for record
(define-public (get-record-physician (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get physician-principal record-data))
  )
)

;; Function to retrieve record creation timestamp
(define-public (get-creation-time (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get created-at record-data))
  )
)

;; Function to get total vault record count
(define-public (get-vault-size)
  (ok (var-get total-records))
)

;; Function to retrieve record data size
(define-public (get-record-size (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get data-size record-data))
  )
)

;; Function to access medical notes for record
(define-public (get-medical-notes (entry-id uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
  )
    (ok (get medical-notes record-data))
  )
)

;; Function to check access permissions
(define-public (check-access-rights (entry-id uint) (accessor principal))
  (let
    (
      (permission-data (unwrap! (map-get? vault-permissions { entry-id: entry-id, accessor: accessor }) ERR_PERMISSION_DENIED))
    )
    (ok (get granted permission-data))
  )
)

;; Comprehensive record update function
(define-public (modify-vault-entry 
  (entry-id uint)
  (updated-patient-code (string-ascii 64))
  (updated-data-size uint)
  (updated-medical-notes (string-ascii 128))
  (updated-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-record (unwrap! (map-get? medical-vault-entries { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify record existence and ownership
    (asserts! (record-exists entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get physician-principal existing-record) tx-sender) ERR_AUTH_FAILED)

    ;; Validate all input parameters
    (asserts! (> (len updated-patient-code) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len updated-patient-code) u65) ERR_INVALID_FORMAT)
    (asserts! (> updated-data-size u0) ERR_SIZE_EXCEEDED)
    (asserts! (< updated-data-size u1000000000) ERR_SIZE_EXCEEDED)
    (asserts! (> (len updated-medical-notes) u0) ERR_INVALID_FORMAT)
    (asserts! (< (len updated-medical-notes) u129) ERR_INVALID_FORMAT)
    (asserts! (validate-tag-list updated-tags) ERR_INVALID_CLASSIFICATION)

    ;; Apply updates to existing record
    (map-set medical-vault-entries
      { entry-id: entry-id }
      (merge existing-record { 
        patient-code: updated-patient-code, 
        data-size: updated-data-size, 
        medical-notes: updated-medical-notes, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

