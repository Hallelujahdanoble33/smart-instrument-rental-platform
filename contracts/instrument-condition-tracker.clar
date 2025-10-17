
;; title: instrument-condition-tracker
;; version: 1.0.0
;; summary: Smart contract for tracking instrument condition
;; description: Documents instrument condition, tracks maintenance history, and implements quality standards for listings

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u2000))
(define-constant ERR-ALREADY-EXISTS (err u2001))
(define-constant ERR-DOES-NOT-EXIST (err u2002))
(define-constant ERR-INVALID-INPUT (err u2003))
(define-constant ERR-INSUFFICIENT-QUALITY (err u2004))
(define-constant ERR-NOT-OWNER (err u2005))
(define-constant ERR-ALREADY-ASSESSED (err u2006))

;; Instrument condition rating (1-5 scale)
(define-constant CONDITION-POOR u1)
(define-constant CONDITION-FAIR u2)
(define-constant CONDITION-GOOD u3)
(define-constant CONDITION-VERY-GOOD u4)
(define-constant CONDITION-EXCELLENT u5)

;; Minimum condition to list an instrument (GOOD or better)
(define-constant MIN-LISTING-CONDITION CONDITION-GOOD)

;; Maintenance types
(define-constant MAINTENANCE-ROUTINE u1)  ;; Regular service/adjustments
(define-constant MAINTENANCE-REPAIR u2)   ;; Fixing issues
(define-constant MAINTENANCE-RESTORATION u3)  ;; Major overhaul

;; Assessment status
(define-constant STATUS-PENDING u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-REJECTED u3)

;; data vars
(define-data-var next-instrument-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-maintenance-id uint u1)

;; Instrument structure
(define-map instruments
  uint  ;; instrument-id
  {
    owner: principal,
    name: (string-utf8 64),
    type: (string-ascii 32),  ;; e.g., "guitar", "violin", "piano"
    make: (string-utf8 64),
    model: (string-utf8 64),
    serial-number: (string-ascii 32),
    year-made: uint,
    current-condition: uint,  ;; 1-5 rating
    is-listable: bool,
    is-currently-listed: bool,
    description: (string-utf8 256),
    last-assessment-id: (optional uint),
    created-at: uint
  }
)

;; Condition Assessment Reports
(define-map condition-assessments
  uint  ;; assessment-id
  {
    instrument-id: uint,
    assessor: principal,  ;; who assessed the instrument
    agreement-id: (optional uint),  ;; optional link to rental agreement
    condition-rating: uint,  ;; 1-5 rating
    details: (string-utf8 256),
    issues-found: (string-utf8 256),
    assessment-date: uint,
    assessment-type: (string-ascii 16),  ;; e.g., "pre-rental", "post-rental", "listing"
    is-verified: bool,
    verified-by: (optional principal),
    photos: (list 5 (string-utf8 128))  ;; URLs to photos stored elsewhere
  }
)

;; Maintenance Records
(define-map maintenance-records
  uint  ;; maintenance-id
  {
    instrument-id: uint,
    maintenance-type: uint,  ;; 1=routine, 2=repair, 3=restoration
    performed-by: principal,
    description: (string-utf8 256),
    parts-replaced: (string-utf8 256),
    cost: uint,
    date: uint,
    recommended-next-service: (optional uint)  ;; date/block height of next service
  }
)

;; Track maintenance history for instruments
(define-map instrument-maintenance-history
  uint  ;; instrument-id
  (list 20 uint)  ;; List of maintenance-ids, max 20 most recent
)

;; Track assessment history for instruments
(define-map instrument-assessment-history
  uint  ;; instrument-id
  (list 20 uint)  ;; List of assessment-ids, max 20 most recent
)

;; Quality standards for different instrument types
(define-map instrument-quality-standards
  (string-ascii 32)  ;; instrument type (e.g., "guitar")
  {
    min-condition-rating: uint,  ;; Minimum condition (1-5)
    required-maintenance-interval: uint,  ;; Blocks between maintenance
    inspection-checklist: (string-utf8 256)  ;; Description of what to check
  }
)

;; Generates a new instrument ID and increments the counter
(define-private (generate-instrument-id)
  (let ((id (var-get next-instrument-id)))
    (var-set next-instrument-id (+ id u1))
    id
  )
)

;; Generates a new assessment ID and increments the counter
(define-private (generate-assessment-id)
  (let ((id (var-get next-assessment-id)))
    (var-set next-assessment-id (+ id u1))
    id
  )
)

;; Generates a new maintenance ID and increments the counter
(define-private (generate-maintenance-id)
  (let ((id (var-get next-maintenance-id)))
    (var-set next-maintenance-id (+ id u1))
    id
  )
)

;; Calculate the current timestamp (block height as a proxy for time)
(define-read-only (get-current-time)
  burn-block-height
)

;; Register a new instrument
(define-public (register-instrument
    (name (string-utf8 64))
    (type (string-ascii 32))
    (make (string-utf8 64))
    (model (string-utf8 64))
    (serial-number (string-ascii 32))
    (year-made uint)
    (description (string-utf8 256)))
  (let (
    (owner tx-sender)
    (instrument-id (generate-instrument-id))
    (current-time (get-current-time))
  )
    ;; Validate inputs
    (asserts! (> year-made u1900) ERR-INVALID-INPUT)  ;; Basic validation for year
    (asserts! (>= (len name) u3) ERR-INVALID-INPUT)  ;; Name should be at least 3 chars
    
    ;; Create the instrument record
    (map-set instruments instrument-id {
      owner: owner,
      name: name,
      type: type,
      make: make,
      model: model,
      serial-number: serial-number,
      year-made: year-made,
      current-condition: u0,  ;; Unassessed initially
      is-listable: false,     ;; Not listable until assessed
      is-currently-listed: false,
      description: description,
      last-assessment-id: none,
      created-at: current-time
    })
    
    ;; Return the new instrument ID
    (ok instrument-id)
  )
)

;; Create a condition assessment
(define-public (create-condition-assessment
    (instrument-id uint)
    (condition-rating uint)
    (details (string-utf8 256))
    (issues-found (string-utf8 256))
    (assessment-type (string-ascii 16))
    (agreement-id (optional uint))
    (photo-urls (list 5 (string-utf8 128))))
  (let (
    (assessor tx-sender)
    (assessment-id (generate-assessment-id))
    (current-time (get-current-time))
    (instrument (unwrap! (map-get? instruments instrument-id) ERR-DOES-NOT-EXIST))
  )
    ;; Validate inputs
    (asserts! (and (>= condition-rating u1) (<= condition-rating u5)) ERR-INVALID-INPUT)
    
    ;; Create the assessment record
    (map-set condition-assessments assessment-id {
      instrument-id: instrument-id,
      assessor: assessor,
      agreement-id: agreement-id,
      condition-rating: condition-rating,
      details: details,
      issues-found: issues-found,
      assessment-date: current-time,
      assessment-type: assessment-type,
      is-verified: false,
      verified-by: none,
      photos: photo-urls
    })
    
    ;; Update the instrument with the new condition rating
    (map-set instruments instrument-id
      (merge instrument {
        current-condition: condition-rating,
        last-assessment-id: (some assessment-id),
        is-listable: (>= condition-rating MIN-LISTING-CONDITION)
      })
    )
    
    ;; Add to instrument's assessment history
    (add-to-assessment-history instrument-id assessment-id)
    
    ;; Return the new assessment ID
    (ok assessment-id)
  )
)

;; Add an assessment to an instrument's history
(define-private (add-to-assessment-history (instrument-id uint) (assessment-id uint))
  (let ((current-history (default-to (list ) (map-get? instrument-assessment-history instrument-id))))
    (map-set instrument-assessment-history 
      instrument-id 
      (unwrap-panic (as-max-len? (append current-history assessment-id) u20)))
  )
)

;; Verify a condition assessment (could be by an independent verifier)
(define-public (verify-assessment (assessment-id uint))
  (let (
    (assessment (unwrap! (map-get? condition-assessments assessment-id) ERR-DOES-NOT-EXIST))
    (verifier tx-sender)
  )
    ;; Make sure it's not already verified
    (asserts! (not (get is-verified assessment)) ERR-ALREADY-ASSESSED)
    ;; Verifier should not be the same as the assessor
    (asserts! (not (is-eq verifier (get assessor assessment))) ERR-NOT-AUTHORIZED)
    
    ;; Update the assessment to be verified
    (map-set condition-assessments assessment-id
      (merge assessment {
        is-verified: true,
        verified-by: (some verifier)
      })
    )
    
    (ok true)
  )
)

;; Record maintenance for an instrument
(define-public (record-maintenance
    (instrument-id uint)
    (maintenance-type uint)
    (description (string-utf8 256))
    (parts-replaced (string-utf8 256))
    (cost uint)
    (recommended-next-service (optional uint)))
  (let (
    (maintenance-id (generate-maintenance-id))
    (current-time (get-current-time))
    (instrument (unwrap! (map-get? instruments instrument-id) ERR-DOES-NOT-EXIST))
    (performer tx-sender)
  )
    ;; Validate inputs
    (asserts! (and (>= maintenance-type u1) (<= maintenance-type u3)) ERR-INVALID-INPUT)
    
    ;; Create the maintenance record
    (map-set maintenance-records maintenance-id {
      instrument-id: instrument-id,
      maintenance-type: maintenance-type,
      performed-by: performer,
      description: description,
      parts-replaced: parts-replaced,
      cost: cost,
      date: current-time,
      recommended-next-service: recommended-next-service
    })
    
    ;; Add to instrument's maintenance history
    (add-to-maintenance-history instrument-id maintenance-id)
    
    ;; Return the new maintenance ID
    (ok maintenance-id)
  )
)

;; Add a maintenance record to an instrument's history
(define-private (add-to-maintenance-history (instrument-id uint) (maintenance-id uint))
  (let ((current-history (default-to (list ) (map-get? instrument-maintenance-history instrument-id))))
    (map-set instrument-maintenance-history 
      instrument-id 
      (unwrap-panic (as-max-len? (append current-history maintenance-id) u20)))
  )
)

;; Update instrument listing status
(define-public (set-instrument-listing-status (instrument-id uint) (is-listed bool))
  (let (
    (instrument (unwrap! (map-get? instruments instrument-id) ERR-DOES-NOT-EXIST))
    (current-condition (get current-condition instrument))
  )
    ;; Verify the caller is the owner of the instrument
    (asserts! (is-eq tx-sender (get owner instrument)) ERR-NOT-OWNER)
    
    ;; Verify instrument meets quality standards if listing
    (asserts! (or (not is-listed) (>= current-condition MIN-LISTING-CONDITION)) ERR-INSUFFICIENT-QUALITY)
    
    ;; Update the listing status
    (map-set instruments instrument-id
      (merge instrument {
        is-currently-listed: is-listed
      })
    )
    
    (ok true)
  )
)

;; Set quality standards for an instrument type
(define-public (set-quality-standards
    (instrument-type (string-ascii 32))
    (min-condition-rating uint)
    (required-maintenance-interval uint)
    (inspection-checklist (string-utf8 256)))
  (begin
    ;; Validate inputs
    (asserts! (and (>= min-condition-rating u1) (<= min-condition-rating u5)) ERR-INVALID-INPUT)
    
    ;; Set the quality standards
    (map-set instrument-quality-standards instrument-type {
      min-condition-rating: min-condition-rating,
      required-maintenance-interval: required-maintenance-interval,
      inspection-checklist: inspection-checklist
    })
    
    (ok true)
  )
)

;; Check if instrument meets quality standards
(define-read-only (check-instrument-quality (instrument-id uint))
  (let (
    (instrument (unwrap! (map-get? instruments instrument-id) ERR-DOES-NOT-EXIST))
    (instrument-type (get type instrument))
    (current-condition (get current-condition instrument))
    (standards (map-get? instrument-quality-standards instrument-type))
  )
    (ok (if (is-none standards)
      ;; If no specific standards are defined, use the default minimum
      (>= current-condition MIN-LISTING-CONDITION)
      ;; Otherwise check against the specific standards
      (>= current-condition (get min-condition-rating (unwrap-panic standards)))
    ))
  )
)

;; Transfer ownership of an instrument
(define-public (transfer-instrument-ownership (instrument-id uint) (new-owner principal))
  (let (
    (instrument (unwrap! (map-get? instruments instrument-id) ERR-DOES-NOT-EXIST))
    (current-owner (get owner instrument))
  )
    ;; Verify the caller is the owner of the instrument
    (asserts! (is-eq tx-sender current-owner) ERR-NOT-OWNER)
    
    ;; Update the ownership
    (map-set instruments instrument-id
      (merge instrument {
        owner: new-owner,
        is-currently-listed: false  ;; Reset listing status on transfer
      })
    )
    
    (ok true)
  )
)

;; Get instrument details
(define-read-only (get-instrument (instrument-id uint))
  (map-get? instruments instrument-id)
)

;; Get assessment details
(define-read-only (get-assessment (assessment-id uint))
  (map-get? condition-assessments assessment-id)
)

;; Get maintenance record details
(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records maintenance-id)
)

;; Get instrument's assessment history
(define-read-only (get-instrument-assessment-history (instrument-id uint))
  (map-get? instrument-assessment-history instrument-id)
)

;; Get instrument's maintenance history
(define-read-only (get-instrument-maintenance-history (instrument-id uint))
  (map-get? instrument-maintenance-history instrument-id)
)

;; Get quality standards for an instrument type
(define-read-only (get-quality-standards (instrument-type (string-ascii 32)))
  (map-get? instrument-quality-standards instrument-type)
)

;; Calculate time since last maintenance
(define-read-only (time-since-last-maintenance (instrument-id uint))
  (let (
    (history (map-get? instrument-maintenance-history instrument-id))
    (current-time (get-current-time))
  )
    (if (or (is-none history) (is-eq (len (default-to (list) history)) u0))
      ;; No maintenance history
      none
      ;; Get the most recent maintenance
      (let (
        (latest-id (unwrap-panic (element-at? (default-to (list) history) u0)))
        (latest-record (unwrap! (map-get? maintenance-records latest-id) none))
        (maintenance-date (get date latest-record))
      )
        (some (- current-time maintenance-date))
      )
    )
  )
)

;; Check if instrument needs maintenance based on standards
(define-read-only (needs-maintenance (instrument-id uint))
  (let (
    (instrument (unwrap! (map-get? instruments instrument-id) (ok false)))
    (instrument-type (get type instrument))
    (standards (map-get? instrument-quality-standards instrument-type))
    (time-since (time-since-last-maintenance instrument-id))
  )
    (ok (if (or (is-none standards) (is-none time-since))
      ;; No standards or no maintenance history
      false
      ;; Check if time since last maintenance exceeds the required interval
      (> (unwrap-panic time-since) (get required-maintenance-interval (unwrap-panic standards)))
    ))
  )
)

