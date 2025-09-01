;; Community Composting Network Smart Contract
;; Coordinates organic waste processing with reward tokens

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-inactive-facility (err u106))
(define-constant err-invalid-waste-type (err u107))

;; Data Variables
(define-data-var total-supply uint u1000000)
(define-data-var next-facility-id uint u1)
(define-data-var next-submission-id uint u1)
(define-data-var reward-rate uint u10) ;; tokens per kg of waste

;; Data Maps
(define-map balances principal uint)
(define-map facilities 
  uint 
  {
    owner: principal,
    name: (string-ascii 50),
    location: (string-ascii 100),
    capacity: uint,
    current-load: uint,
    is-active: bool,
    processing-rate: uint,
    total-processed: uint
  }
)

(define-map waste-submissions
  uint
  {
    submitter: principal,
    facility-id: uint,
    waste-type: (string-ascii 20),
    amount: uint,
    timestamp: uint,
    processed: bool,
    reward-claimed: bool
  }
)

(define-map user-stats
  principal
  {
    total-submitted: uint,
    total-rewards: uint,
    submissions-count: uint
  }
)

(define-map approved-waste-types (string-ascii 20) bool)

;; Initialize approved waste types
(map-set approved-waste-types "food-scraps" true)
(map-set approved-waste-types "yard-waste" true)
(map-set approved-waste-types "coffee-grounds" true)
(map-set approved-waste-types "vegetable-peels" true)
(map-set approved-waste-types "fruit-waste" true)

;; Token Functions
(define-public (transfer (amount uint) (sender principal) (recipient principal))
  (let ((sender-balance (default-to u0 (map-get? balances sender))))
    (if (>= sender-balance amount)
      (begin
        (map-set balances sender (- sender-balance amount))
        (map-set balances recipient 
          (+ (default-to u0 (map-get? balances recipient)) amount))
        (ok true))
      err-insufficient-balance)))

(define-read-only (get-balance (user principal))
  (default-to u0 (map-get? balances user)))

(define-public (mint-tokens (recipient principal) (amount uint))
  (if (is-eq tx-sender contract-owner)
    (begin
      (map-set balances recipient 
        (+ (get-balance recipient) amount))
      (var-set total-supply (+ (var-get total-supply) amount))
      (ok true))
    err-owner-only))

;; Facility Management
(define-public (register-facility 
  (name (string-ascii 50))
  (location (string-ascii 100))
  (capacity uint)
  (processing-rate uint))
  (let ((facility-id (var-get next-facility-id)))
    (map-set facilities facility-id
      {
        owner: tx-sender,
        name: name,
        location: location,
        capacity: capacity,
        current-load: u0,
        is-active: true,
        processing-rate: processing-rate,
        total-processed: u0
      })
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)))

(define-public (update-facility-status (facility-id uint) (is-active bool))
  (let ((facility (unwrap! (map-get? facilities facility-id) err-not-found)))
    (if (is-eq (get owner facility) tx-sender)
      (begin
        (map-set facilities facility-id
          (merge facility { is-active: is-active }))
        (ok true))
      err-unauthorized)))

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities facility-id))

(define-read-only (get-facility-capacity (facility-id uint))
  (match (map-get? facilities facility-id)
    facility (ok (- (get capacity facility) (get current-load facility)))
    err-not-found))

;; Waste Submission Functions
(define-public (submit-waste 
  (facility-id uint)
  (waste-type (string-ascii 20))
  (amount uint))
  (let (
    (facility (unwrap! (map-get? facilities facility-id) err-not-found))
    (submission-id (var-get next-submission-id))
    (available-capacity (- (get capacity facility) (get current-load facility)))
  )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (get is-active facility) err-inactive-facility)
    (asserts! (default-to false (map-get? approved-waste-types waste-type)) err-invalid-waste-type)
    (asserts! (<= amount available-capacity) err-insufficient-balance)
    
    ;; Create submission record
    (map-set waste-submissions submission-id
      {
        submitter: tx-sender,
        facility-id: facility-id,
        waste-type: waste-type,
        amount: amount,
        timestamp: block-height,
        processed: false,
        reward-claimed: false
      })
    
    ;; Update facility load
    (map-set facilities facility-id
      (merge facility { current-load: (+ (get current-load facility) amount) }))
    
    ;; Update user stats
    (let ((user-stats (default-to 
      { total-submitted: u0, total-rewards: u0, submissions-count: u0 }
      (map-get? user-stats tx-sender))))
      (map-set user-stats tx-sender
        {
          total-submitted: (+ (get total-submitted user-stats) amount),
          total-rewards: (get total-rewards user-stats),
          submissions-count: (+ (get submissions-count user-stats) u1)
        }))
    
    (var-set next-submission-id (+ submission-id u1))
    (ok submission-id)))

;; Processing Functions
(define-public (process-waste (submission-id uint))
  (let (
    (submission (unwrap! (map-get? waste-submissions submission-id) err-not-found))
    (facility (unwrap! (map-get? facilities (get facility-id submission)) err-not-found))
  )
    (asserts! (is-eq (get owner facility) tx-sender) err-unauthorized)
    (asserts! (not (get processed submission)) err-already-exists)
    
    ;; Mark as processed
    (map-set waste-submissions submission-id
      (merge submission { processed: true }))
    
    ;; Update facility stats
    (map-set facilities (get facility-id submission)
      (merge facility 
        {
          current-load: (- (get current-load facility) (get amount submission)),
          total-processed: (+ (get total-processed facility) (get amount submission))
        }))
    
    (ok true)))

;; Reward Functions
(define-public (claim-reward (submission-id uint))
  (let (
    (submission (unwrap! (map-get? waste-submissions submission-id) err-not-found))
    (reward-amount (* (get amount submission) (var-get reward-rate)))
  )
    (asserts! (is-eq (get submitter submission) tx-sender) err-unauthorized)
    (asserts! (get processed submission) err-unauthorized)
    (asserts! (not (get reward-claimed submission)) err-already-exists)
    
    ;; Mark reward as claimed
    (map-set waste-submissions submission-id
      (merge submission { reward-claimed: true }))
    
    ;; Award tokens
    (map-set balances tx-sender
      (+ (get-balance tx-sender) reward-amount))
    
    ;; Update user stats
    (let ((user-stats (default-to 
      { total-submitted: u0, total-rewards: u0, submissions-count: u0 }
      (map-get? user-stats tx-sender))))
      (map-set user-stats tx-sender
        (merge user-stats { total-rewards: (+ (get total-rewards user-stats) reward-amount) })))
    
    (ok reward-amount)))

;; Admin Functions
(define-public (set-reward-rate (new-rate uint))
  (if (is-eq tx-sender contract-owner)
    (begin
      (var-set reward-rate new-rate)
      (ok true))
    err-owner-only))

(define-public (add-waste-type (waste-type (string-ascii 20)))
  (if (is-eq tx-sender contract-owner)
    (begin
      (map-set approved-waste-types waste-type true)
      (ok true))
    err-owner-only))

(define-public (remove-waste-type (waste-type (string-ascii 20)))
  (if (is-eq tx-sender contract-owner)
    (begin
      (map-delete approved-waste-types waste-type)
      (ok true))
    err-owner-only))

;; Read-only Functions
(define-read-only (get-submission (submission-id uint))
  (map-get? waste-submissions submission-id))

(define-read-only (get-user-stats (user principal))
  (default-to 
    { total-submitted: u0, total-rewards: u0, submissions-count: u0 }
    (map-get? user-stats user)))

(define-read-only (get-reward-rate)
  (var-get reward-rate))

(define-read-only (get-total-supply)
  (var-get total-supply))

(define-read-only (is-waste-type-approved (waste-type (string-ascii 20)))
  (default-to false (map-get? approved-waste-types waste-type)))

(define-read-only (calculate-reward (amount uint))
  (* amount (var-get reward-rate)))

;; Utility Functions
(define-read-only (get-facility-efficiency (facility-id uint))
  (match (map-get? facilities facility-id)
    facility 
      (if (> (get total-processed facility) u0)
        (ok (/ (* (get total-processed facility) u100) (get capacity facility)))
        (ok u0))
    err-not-found))

(define-read-only (get-network-stats)
  {
    total-facilities: (- (var-get next-facility-id) u1),
    total-submissions: (- (var-get next-submission-id) u1),
    current-reward-rate: (var-get reward-rate),
    total-token-supply: (var-get total-supply)
  })

;; Batch processing for efficiency
(define-public (batch-process-submissions (submission-ids (list 10 uint)))
  (fold process-single-submission submission-ids (ok u0)))

(define-private (process-single-submission (submission-id uint) (previous-result (response uint uint)))
  (match previous-result
    success-val (process-waste submission-id)
    error-val (err error-val)))

;; Emergency functions
(define-public (emergency-pause-facility (facility-id uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? facilities facility-id)
      facility 
        (begin
          (map-set facilities facility-id
            (merge facility { is-active: false }))
          (ok true))
      err-not-found)
    err-owner-only))

;; Initialize contract with owner balance
(map-set balances contract-owner u100000)