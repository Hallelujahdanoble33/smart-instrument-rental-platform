
;; title: rental-agreement-manager
;; version: 1.0.0
;; summary: Smart contract for managing instrument rental agreements
;; description: Handles rental agreements, deposits, terms, and dispute resolution for the instrument rental platform

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u1000))
(define-constant ERR-ALREADY-EXISTS (err u1001))
(define-constant ERR-DOES-NOT-EXIST (err u1002))
(define-constant ERR-INVALID-AMOUNT (err u1003))
(define-constant ERR-AGREEMENT-ACTIVE (err u1004))
(define-constant ERR-AGREEMENT-INACTIVE (err u1005))
(define-constant ERR-AGREEMENT-COMPLETED (err u1006))
(define-constant ERR-AGREEMENT-CANCELLED (err u1007))
(define-constant ERR-INSUFFICIENT-FUNDS (err u1008))
(define-constant ERR-INVALID-DATES (err u1009))
(define-constant ERR-LATE-RETURN (err u1010))

;; Agreement status constants
(define-constant STATUS-PENDING u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)
(define-constant STATUS-DISPUTED u5)
(define-constant STATUS-OVERDUE u6)

;; data vars
(define-data-var next-agreement-id uint u1)
(define-data-var platform-fee-percentage uint u5)  ;; 5% platform fee

;; Rental Agreement structure
(define-map rental-agreements
  uint  ;; agreement-id
  {
    owner: principal,
    renter: principal,
    instrument-id: (string-ascii 32),
    start-date: uint,
    end-date: uint,
    daily-rate: uint,
    deposit-amount: uint,
    status: uint,
    total-paid: uint,
    extension-days: uint,
    late-fee-daily-rate: uint,
    usage-restrictions: (string-utf8 256),
    created-at: uint
  }
)

;; Track deposits in escrow
(define-map deposits
  uint  ;; agreement-id
  {
    amount: uint,
    locked-until: uint,
    released: bool
  }
)

;; Track disputes
(define-map disputes
  uint  ;; agreement-id
  {
    initiated-by: principal,
    reason: (string-utf8 256),
    timestamp: uint,
    resolved: bool,
    resolution-details: (optional (string-utf8 256))
  }
)

;; Track reviews for renters and owners
(define-map reviews
  {agreement-id: uint, reviewer: principal}
  {
    reviewed-principal: principal,
    rating: uint,  ;; 1-5 rating
    comment: (string-utf8 256),
    timestamp: uint
  }
)

;; Track user reputation scores
(define-map user-reputation
  principal
  {
    total-ratings: uint,
    total-score: uint,
    completed-agreements: uint
  }
)

;; Track rental history for users
(define-map rental-history
  principal
  (list 20 uint)  ;; List of agreement IDs, max 20 most recent
)

;; Generates a new agreement ID and increments the counter
(define-private (generate-agreement-id)
  (let ((id (var-get next-agreement-id)))
    (var-set next-agreement-id (+ id u1))
    id
  )
)

;; Calculate the current timestamp (block height as a proxy for time)
(define-read-only (get-current-time)
  burn-block-height
)

;; Calculate total rental cost
(define-read-only (calculate-rental-cost (daily-rate uint) (start-date uint) (end-date uint))
  (let (
    (days-count (if (> end-date start-date)
                  (- end-date start-date)
                  u0))
  )
    (* daily-rate days-count)
  )
)

;; Calculate platform fee
(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u100)
)

;; Create a new rental agreement
(define-public (create-rental-agreement
    (instrument-id (string-ascii 32))
    (renter principal)
    (start-date uint)
    (end-date uint)
    (daily-rate uint)
    (deposit-amount uint)
    (late-fee-daily-rate uint)
    (usage-restrictions (string-utf8 256)))
  (let (
    (owner tx-sender)
    (agreement-id (generate-agreement-id))
    (current-time (get-current-time))
  )
    ;; Validate inputs
    (asserts! (> daily-rate u0) ERR-INVALID-AMOUNT)
    (asserts! (>= deposit-amount (* daily-rate u2)) ERR-INVALID-AMOUNT)  ;; Deposit must be at least 2 days of rental
    (asserts! (> end-date start-date) ERR-INVALID-DATES)
    (asserts! (>= start-date current-time) ERR-INVALID-DATES)
    
    ;; Create the agreement
    (map-set rental-agreements agreement-id {
      owner: owner,
      renter: renter,
      instrument-id: instrument-id,
      start-date: start-date,
      end-date: end-date,
      daily-rate: daily-rate,
      deposit-amount: deposit-amount,
      status: STATUS-PENDING,
      total-paid: u0,
      extension-days: u0,
      late-fee-daily-rate: late-fee-daily-rate,
      usage-restrictions: usage-restrictions,
      created-at: current-time
    })
    
    ;; Update rental history for owner
    (add-to-rental-history owner agreement-id)
    
    ;; Return the new agreement ID
    (ok agreement-id)
  )
)

;; Add an agreement to a user's rental history
(define-private (add-to-rental-history (user principal) (agreement-id uint))
  (let ((current-history (default-to (list ) (map-get? rental-history user))))
    (map-set rental-history 
      user 
      (unwrap-panic (as-max-len? (append current-history agreement-id) u20)))
  )
)

;; Pay deposit to accept a rental agreement
(define-public (pay-deposit (agreement-id uint))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (deposit-amount (get deposit-amount agreement))
    (end-date (get end-date agreement))
  )
    ;; Verify preconditions
    (asserts! (is-eq tx-sender (get renter agreement)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status agreement) STATUS-PENDING) ERR-AGREEMENT-ACTIVE)
    
    ;; Transfer STX from renter to contract
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    
    ;; Update deposit records
    (map-set deposits agreement-id {
      amount: deposit-amount,
      locked-until: end-date,
      released: false
    })
    
    ;; Update agreement status
    (map-set rental-agreements agreement-id 
      (merge agreement {
        status: STATUS-ACTIVE
      })
    )
    
    ;; Update rental history for renter
    (add-to-rental-history tx-sender agreement-id)
    
    (ok true)
  )
)

;; Cancel a pending agreement (can only be done before deposit is paid)
(define-public (cancel-agreement (agreement-id uint))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (owner (get owner agreement))
    (renter (get renter agreement))
  )
    ;; Verify caller is either owner or renter
    (asserts! (or (is-eq tx-sender owner) (is-eq tx-sender renter)) ERR-NOT-AUTHORIZED)
    ;; Only pending agreements can be cancelled this way
    (asserts! (is-eq (get status agreement) STATUS-PENDING) ERR-AGREEMENT-ACTIVE)
    
    ;; Update agreement status
    (map-set rental-agreements agreement-id 
      (merge agreement {
        status: STATUS-CANCELLED
      })
    )
    
    (ok true)
  )
)

;; Complete a rental (returns deposit if no issues)
(define-public (complete-rental (agreement-id uint))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (deposit-info (unwrap! (map-get? deposits agreement-id) ERR-DOES-NOT-EXIST))
    (owner (get owner agreement))
    (renter (get renter agreement))
    (deposit-amount (get amount deposit-info))
    (current-time (get-current-time))
  )
    ;; Verify preconditions
    (asserts! (is-eq tx-sender owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status agreement) STATUS-ACTIVE) ERR-AGREEMENT-INACTIVE)
    (asserts! (not (get released deposit-info)) ERR-AGREEMENT-COMPLETED)
    
    ;; Release deposit back to renter
    (try! (as-contract (stx-transfer? deposit-amount tx-sender renter)))
    
    ;; Update deposit status
    (map-set deposits agreement-id 
      (merge deposit-info {
        released: true
      })
    )
    
    ;; Update agreement status
    (map-set rental-agreements agreement-id 
      (merge agreement {
        status: STATUS-COMPLETED
      })
    )
    
    ;; Update reputation for both parties
    (update-completion-stats owner)
    (update-completion-stats renter)
    
    (ok true)
  )
)

;; Update user completion stats
(define-private (update-completion-stats (user principal))
  (let (
    (reputation (default-to {total-ratings: u0, total-score: u0, completed-agreements: u0} 
                 (map-get? user-reputation user)))
    (completed (get completed-agreements reputation))
  )
    (map-set user-reputation 
      user 
      (merge reputation {
        completed-agreements: (+ completed u1)
      })
    )
  )
)

;; Request an extension for rental period
(define-public (request-extension (agreement-id uint) (additional-days uint))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (renter (get renter agreement))
    (daily-rate (get daily-rate agreement))
    (extension-cost (* daily-rate additional-days))
  )
    ;; Verify preconditions
    (asserts! (is-eq tx-sender renter) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status agreement) STATUS-ACTIVE) ERR-AGREEMENT-INACTIVE)
    (asserts! (> additional-days u0) ERR-INVALID-AMOUNT)
    
    ;; Pay for the extension
    (try! (stx-transfer? extension-cost tx-sender (as-contract tx-sender)))
    
    ;; Update the agreement
    (map-set rental-agreements agreement-id 
      (merge agreement {
        extension-days: (+ (get extension-days agreement) additional-days),
        end-date: (+ (get end-date agreement) additional-days),
        total-paid: (+ (get total-paid agreement) extension-cost)
      })
    )
    
    (ok true)
  )
)

;; Report a dispute for an agreement
(define-public (report-dispute (agreement-id uint) (reason (string-utf8 256)))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (owner (get owner agreement))
    (renter (get renter agreement))
    (current-time (get-current-time))
  )
    ;; Verify caller is either owner or renter
    (asserts! (or (is-eq tx-sender owner) (is-eq tx-sender renter)) ERR-NOT-AUTHORIZED)
    ;; Only active agreements can have disputes
    (asserts! (is-eq (get status agreement) STATUS-ACTIVE) ERR-AGREEMENT-INACTIVE)
    
    ;; Create dispute record
    (map-set disputes agreement-id {
      initiated-by: tx-sender,
      reason: reason,
      timestamp: current-time,
      resolved: false,
      resolution-details: none
    })
    
    ;; Update agreement status
    (map-set rental-agreements agreement-id 
      (merge agreement {
        status: STATUS-DISPUTED
      })
    )
    
    (ok true)
  )
)

;; Resolve a dispute (can only be done by contract administrator in a real implementation)
;; In this demo, either party can resolve for simplicity
(define-public (resolve-dispute (agreement-id uint) (resolution-details (string-utf8 256)) (refund-percentage uint))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (deposit-info (unwrap! (map-get? deposits agreement-id) ERR-DOES-NOT-EXIST))
    (dispute (unwrap! (map-get? disputes agreement-id) ERR-DOES-NOT-EXIST))
    (owner (get owner agreement))
    (renter (get renter agreement))
    (deposit-amount (get amount deposit-info))
    (current-time (get-current-time))
    (refund-amount (/ (* deposit-amount refund-percentage) u100))
  )
    ;; Verify caller is either owner or renter (in real implementation would be admin or multisig)
    (asserts! (or (is-eq tx-sender owner) (is-eq tx-sender renter)) ERR-NOT-AUTHORIZED)
    ;; Only disputed agreements can be resolved
    (asserts! (is-eq (get status agreement) STATUS-DISPUTED) ERR-AGREEMENT-INACTIVE)
    ;; Verify deposit hasn't been released
    (asserts! (not (get released deposit-info)) ERR-AGREEMENT-COMPLETED)
    ;; Verify refund percentage is valid
    (asserts! (<= refund-percentage u100) ERR-INVALID-AMOUNT)
    
    ;; Update dispute record
    (map-set disputes agreement-id 
      (merge dispute {
        resolved: true,
        resolution-details: (some resolution-details)
      })
    )
    
    ;; Split deposit according to refund percentage
    ;; First attempt to send the refund to the renter if needed
    (if (> refund-amount u0)
      (try! (as-contract (stx-transfer? refund-amount tx-sender renter)))
      true
    )
    
    ;; Then attempt to send the remainder to the owner if needed
    (if (< refund-percentage u100)
      (try! (as-contract (stx-transfer? (- deposit-amount refund-amount) tx-sender owner)))
      true
    )
    
    ;; Update deposit status
    (map-set deposits agreement-id 
      (merge deposit-info {
        released: true
      })
    )
    
    ;; Update agreement status
    (map-set rental-agreements agreement-id 
      (merge agreement {
        status: STATUS-COMPLETED
      })
    )
    
    (ok true)
  )
)

;; Submit a review for a completed rental
(define-public (submit-review (agreement-id uint) (rating uint) (comment (string-utf8 256)))
  (let (
    (agreement (unwrap! (map-get? rental-agreements agreement-id) ERR-DOES-NOT-EXIST))
    (owner (get owner agreement))
    (renter (get renter agreement))
    (current-time (get-current-time))
    (reviewed-principal (if (is-eq tx-sender owner) renter owner))
  )
    ;; Verify preconditions
    (asserts! (or (is-eq tx-sender owner) (is-eq tx-sender renter)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status agreement) STATUS-COMPLETED) ERR-AGREEMENT-ACTIVE)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-AMOUNT)  ;; Rating must be 1-5
    
    ;; Create review
    (map-set reviews 
      {agreement-id: agreement-id, reviewer: tx-sender}
      {
        reviewed-principal: reviewed-principal,
        rating: rating,
        comment: comment,
        timestamp: current-time
      }
    )
    
    ;; Update reputation
    (update-reputation reviewed-principal rating)
    
    (ok true)
  )
)

;; Update user reputation with a new rating
(define-private (update-reputation (user principal) (rating uint))
  (let (
    (reputation (default-to {total-ratings: u0, total-score: u0, completed-agreements: u0} 
                 (map-get? user-reputation user)))
    (current-ratings (get total-ratings reputation))
    (current-score (get total-score reputation))
  )
    (map-set user-reputation 
      user 
      (merge reputation {
        total-ratings: (+ current-ratings u1),
        total-score: (+ current-score rating)
      })
    )
  )
)

;; Get agreement details
(define-read-only (get-agreement (agreement-id uint))
  (map-get? rental-agreements agreement-id)
)

;; Get deposit details
(define-read-only (get-deposit (agreement-id uint))
  (map-get? deposits agreement-id)
)

;; Get dispute details
(define-read-only (get-dispute (agreement-id uint))
  (map-get? disputes agreement-id)
)

;; Get review by agreement and reviewer
(define-read-only (get-review (agreement-id uint) (reviewer principal))
  (map-get? reviews {agreement-id: agreement-id, reviewer: reviewer})
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation user)
)

;; Calculate average rating for a user
(define-read-only (get-average-rating (user principal))
  (let (
    (reputation (default-to {total-ratings: u0, total-score: u0, completed-agreements: u0} 
                 (map-get? user-reputation user)))
    (total-ratings (get total-ratings reputation))
    (total-score (get total-score reputation))
  )
    (if (> total-ratings u0)
      (/ total-score total-ratings)
      u0
    )
  )
)

