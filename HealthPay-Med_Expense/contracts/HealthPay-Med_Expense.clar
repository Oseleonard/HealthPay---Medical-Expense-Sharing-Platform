;; HealthPay - Medical Expense Sharing Platform
;; A decentralized platform for sharing medical expenses among community members

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-expense-not-found (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-voting-closed (err u106))
(define-constant err-unauthorized (err u107))
(define-constant err-invalid-status (err u108))
(define-constant err-expense-already-processed (err u109))

;; Data Variables
(define-data-var next-expense-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% (250/10000)
(define-data-var min-contribution uint u1000000) ;; 1 STX minimum
(define-data-var voting-period uint u1008) ;; ~1 week in transaction cycles
(define-data-var block-counter uint u0) ;; Manual block counter
(define-data-var transaction-counter uint u0) ;; Track total transactions

;; Helper function to increment block counter
(define-private (increment-block-counter)
  (let ((current (var-get block-counter))
        (tx-count (var-get transaction-counter)))
    (var-set block-counter (+ current u1))
    (var-set transaction-counter (+ tx-count u1))
    (+ current u1)))

;; Get current block height equivalent
(define-read-only (get-current-block)
  (var-get block-counter))

(define-map members principal 
  {
    balance: uint,
    total-contributed: uint,
    total-received: uint,
    active: bool,
    join-block: uint
  })

(define-map expenses uint
  {
    submitter: principal,
    amount: uint,
    description: (string-utf8 500),
    medical-category: (string-ascii 50),
    submission-block: uint,
    status: (string-ascii 20), ;; "pending", "approved", "rejected", "paid"
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    voting-deadline: uint
  })

(define-map expense-votes {expense-id: uint, voter: principal} bool)
(define-map expense-documents uint (list 10 (string-utf8 200)))

;; Member Management Functions

(define-public (join-platform (initial-contribution uint))
  (let ((member-exists (is-some (map-get? members tx-sender)))
        (current-block-num (increment-block-counter)))
    (asserts! (not member-exists) err-not-member)
    (asserts! (>= initial-contribution (var-get min-contribution)) err-invalid-amount)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? initial-contribution tx-sender (as-contract tx-sender)))
    
    ;; Add member
    (map-set members tx-sender
      {
        balance: initial-contribution,
        total-contributed: initial-contribution,
        total-received: u0,
        active: true,
        join-block: current-block-num
      })
    
    (print {event: "member-joined", member: tx-sender, contribution: initial-contribution})
    (ok true)))

(define-public (contribute (amount uint))
  (let ((member-data (unwrap! (map-get? members tx-sender) err-not-member))
        (current-block-num (increment-block-counter)))
    (asserts! (get active member-data) err-not-member)
    (asserts! (>= amount (var-get min-contribution)) err-invalid-amount)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update member balance
    (map-set members tx-sender
      (merge member-data
        {
          balance: (+ (get balance member-data) amount),
          total-contributed: (+ (get total-contributed member-data) amount)
        }))
    
    (print {event: "contribution-made", member: tx-sender, amount: amount, block: current-block-num})
    (ok true)))

;; Expense Submission Functions

(define-public (submit-expense 
    (amount uint) 
    (description (string-utf8 500)) 
    (medical-category (string-ascii 50))
    (documents (list 10 (string-utf8 200))))
  (let ((member-data (unwrap! (map-get? members tx-sender) err-not-member))
        (expense-id (var-get next-expense-id))
        (current-block-num (increment-block-counter)))
    
    (asserts! (get active member-data) err-not-member)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Create expense record
    (map-set expenses expense-id
      {
        submitter: tx-sender,
        amount: amount,
        description: description,
        medical-category: medical-category,
        submission-block: current-block-num,
        status: "pending",
        votes-for: u0,
        votes-against: u0,
        total-votes: u0,
        voting-deadline: (+ current-block-num (var-get voting-period))
      })
    
    ;; Store documents if provided
    (if (> (len documents) u0)
      (map-set expense-documents expense-id documents)
      true)
    
    ;; Increment expense ID
    (var-set next-expense-id (+ expense-id u1))
    
    (print {event: "expense-submitted", expense-id: expense-id, submitter: tx-sender, amount: amount})
    (ok expense-id)))

;; Voting Functions

(define-public (vote-on-expense (expense-id uint) (approve bool))
  (let ((expense-data (unwrap! (map-get? expenses expense-id) err-expense-not-found))
        (member-data (unwrap! (map-get? members tx-sender) err-not-member))
        (vote-key {expense-id: expense-id, voter: tx-sender})
        (current-block-num (increment-block-counter)))
    
    (asserts! (get active member-data) err-not-member)
    (asserts! (is-eq (get status expense-data) "pending") err-voting-closed)
    (asserts! (<= current-block-num (get voting-deadline expense-data)) err-voting-closed)
    (asserts! (is-none (map-get? expense-votes vote-key)) err-already-voted)
    
    ;; Record vote
    (map-set expense-votes vote-key approve)
    
    ;; Update expense vote counts
    (map-set expenses expense-id
      (merge expense-data
        {
          votes-for: (if approve (+ (get votes-for expense-data) u1) (get votes-for expense-data)),
          votes-against: (if approve (get votes-against expense-data) (+ (get votes-against expense-data) u1)),
          total-votes: (+ (get total-votes expense-data) u1)
        }))
    
    (print {event: "vote-cast", expense-id: expense-id, voter: tx-sender, approve: approve})
    (ok true)))

;; Expense Processing Functions

(define-public (process-expense (expense-id uint))
  (let ((expense-data (unwrap! (map-get? expenses expense-id) err-expense-not-found))
        (current-block-num (increment-block-counter)))
    
    (asserts! (is-eq (get status expense-data) "pending") err-expense-already-processed)
    (asserts! (> current-block-num (get voting-deadline expense-data)) err-voting-closed)
    
    (let ((approval-threshold (/ (get total-votes expense-data) u2))
          (approved (> (get votes-for expense-data) approval-threshold)))
      
      ;; Update expense status
      (map-set expenses expense-id
        (merge expense-data
          {status: (if approved "approved" "rejected")}))
      
      ;; Print event
      (print {event: "expense-processed", expense-id: expense-id, approved: approved})
      
      ;; Handle distribution based on approval
      (if approved
        (begin
          (try! (distribute-expense expense-id))
          (ok true))
        (ok false)))))

(define-private (distribute-expense (expense-id uint))
  (let ((expense-data (unwrap! (map-get? expenses expense-id) err-expense-not-found))
        (submitter (get submitter expense-data))
        (amount (get amount expense-data))
        (platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
        (net-amount (- amount platform-fee)))
    
    ;; Transfer net amount to submitter
    (try! (as-contract (stx-transfer? net-amount tx-sender submitter)))
    
    ;; Update submitter's received amount
    (let ((submitter-data (unwrap! (map-get? members submitter) err-not-member)))
      (map-set members submitter
        (merge submitter-data
          {total-received: (+ (get total-received submitter-data) net-amount)})))
    
    ;; Update expense status to paid
    (map-set expenses expense-id
      (merge expense-data {status: "paid"}))
    
    (print {event: "expense-paid", expense-id: expense-id, amount: net-amount, fee: platform-fee})
    (ok true)))

;; Query Functions

(define-read-only (get-member-info (member principal))
  (map-get? members member))

(define-read-only (get-expense-info (expense-id uint))
  (map-get? expenses expense-id))

(define-read-only (get-expense-documents (expense-id uint))
  (map-get? expense-documents expense-id))

(define-read-only (get-member-vote (expense-id uint) (voter principal))
  (map-get? expense-votes {expense-id: expense-id, voter: voter}))

(define-read-only (get-platform-stats)
  {
    next-expense-id: (var-get next-expense-id),
    platform-fee-rate: (var-get platform-fee-rate),
    min-contribution: (var-get min-contribution),
    voting-period: (var-get voting-period),
    current-block: (var-get block-counter),
    total-transactions: (var-get transaction-counter)
  })

(define-read-only (is-member-active (member principal))
  (match (map-get? members member)
    member-data (get active member-data)
    false))

;; Admin Functions

(define-public (update-platform-fee (new-rate uint))
  (let ((current-block-num (increment-block-counter)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (print {event: "fee-updated", new-rate: new-rate, block: current-block-num})
    (ok true)))

(define-public (update-min-contribution (new-min uint))
  (let ((current-block-num (increment-block-counter)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-contribution new-min)
    (print {event: "min-contribution-updated", new-min: new-min, block: current-block-num})
    (ok true)))

(define-public (update-voting-period (new-period uint))
  (let ((current-block-num (increment-block-counter)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= new-period u10) err-invalid-amount) ;; Min 10 transaction cycles
    (var-set voting-period new-period)
    (print {event: "voting-period-updated", new-period: new-period, block: current-block-num})
    (ok true)))

(define-public (deactivate-member (member principal))
  (let ((member-data (unwrap! (map-get? members member) err-not-member))
        (current-block-num (increment-block-counter)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set members member
      (merge member-data {active: false}))
    (print {event: "member-deactivated", member: member, block: current-block-num})
    (ok true)))

;; Emergency withdraw (owner only)
(define-public (emergency-withdraw (amount uint))
  (let ((current-block-num (increment-block-counter)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (print {event: "emergency-withdraw", amount: amount, block: current-block-num})
    (ok true)))

;; Member withdrawal function (for leaving the platform)
(define-public (withdraw-balance)
  (let ((member-data (unwrap! (map-get? members tx-sender) err-not-member))
        (balance (get balance member-data))
        (current-block-num (increment-block-counter)))
    
    (asserts! (get active member-data) err-not-member)
    (asserts! (> balance u0) err-insufficient-balance)
    
    ;; Transfer balance back to member
    (try! (as-contract (stx-transfer? balance tx-sender tx-sender)))
    
    ;; Update member status
    (map-set members tx-sender
      (merge member-data 
        {
          balance: u0,
          active: false
        }))
    
    (print {event: "member-withdrew", member: tx-sender, amount: balance, block: current-block-num})
    (ok balance)))

;; Initialize contract
(begin
  (print {event: "contract-deployed", owner: contract-owner}))