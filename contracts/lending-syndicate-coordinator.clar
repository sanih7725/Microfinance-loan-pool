;; Lending Syndicate Coordinator
;; Microfinance loan pooling and syndication platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-loan-active (err u104))
(define-constant err-already-funded (err u105))
(define-constant err-repayment-complete (err u106))
(define-constant err-default (err u107))

;; Data Variables
(define-data-var loan-nonce uint u0)
(define-data-var syndicate-nonce uint u0)
(define-data-var total-pool-balance uint u0)
(define-data-var default-rate uint u5) ;; 5% default threshold

;; Loan Requests
(define-map loan-requests
  { loan-id: uint }
  {
    borrower: principal,
    amount-requested: uint,
    interest-rate: uint,
    duration-blocks: uint,
    purpose: (string-ascii 200),
    credit-score: uint,
    is-funded: bool,
    is-active: bool,
    request-block: uint
  }
)

;; Loan Syndicates
(define-map loan-syndicates
  { loan-id: uint }
  {
    total-funded: uint,
    lender-count: uint,
    disbursement-block: uint,
    maturity-block: uint,
    total-repaid: uint,
    is-defaulted: bool
  }
)

;; Lender Positions
(define-map lender-positions
  { loan-id: uint, lender: principal }
  {
    amount-invested: uint,
    share-percentage: uint,
    returns-claimed: uint,
    investment-block: uint
  }
)

;; Repayment Schedule
(define-map repayment-schedule
  { loan-id: uint, payment-id: uint }
  {
    due-block: uint,
    amount-due: uint,
    amount-paid: uint,
    is-paid: bool
  }
)

;; Borrower Credit History
(define-map borrower-history
  { borrower: principal }
  {
    total-borrowed: uint,
    total-repaid: uint,
    active-loans: uint,
    defaulted-loans: uint,
    credit-score: uint
  }
)

;; Lender Pool Contributions
(define-map lender-pool
  { lender: principal }
  {
    total-invested: uint,
    total-returns: uint,
    active-investments: uint
  }
)

;; Read-only functions

(define-read-only (get-loan (loan-id uint))
  (map-get? loan-requests { loan-id: loan-id })
)

(define-read-only (get-syndicate (loan-id uint))
  (map-get? loan-syndicates { loan-id: loan-id })
)

(define-read-only (get-lender-position (loan-id uint) (lender principal))
  (map-get? lender-positions { loan-id: loan-id, lender: lender })
)

(define-read-only (get-borrower-history (borrower principal))
  (map-get? borrower-history { borrower: borrower })
)

(define-read-only (get-pool-balance)
  (ok (var-get total-pool-balance))
)

(define-read-only (calculate-returns (loan-id uint) (lender principal))
  (match (map-get? lender-positions { loan-id: loan-id, lender: lender })
    position
      (match (map-get? loan-syndicates { loan-id: loan-id })
        syndicate
          (let
            (
              (share (get share-percentage position))
              (total-repaid (get total-repaid syndicate))
              (lender-share (/ (* total-repaid share) u100))
            )
            (ok (- lender-share (get returns-claimed position)))
          )
        err-not-found
      )
    err-not-found
  )
)

;; Public functions

(define-public (request-loan
  (amount-requested uint)
  (interest-rate uint)
  (duration-blocks uint)
  (purpose (string-ascii 200)))
  (let
    (
      (loan-id (var-get loan-nonce))
      (borrower-hist (default-to
        { total-borrowed: u0, total-repaid: u0, active-loans: u0, defaulted-loans: u0, credit-score: u100 }
        (map-get? borrower-history { borrower: tx-sender })))
    )
    (asserts! (> amount-requested u0) err-insufficient-funds)
    (asserts! (> duration-blocks u0) err-insufficient-funds)
    
    (map-set loan-requests
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        amount-requested: amount-requested,
        interest-rate: interest-rate,
        duration-blocks: duration-blocks,
        purpose: purpose,
        credit-score: (get credit-score borrower-hist),
        is-funded: false,
        is-active: false,
        request-block: stacks-block-height
      }
    )
    
    (var-set loan-nonce (+ loan-id u1))
    (ok loan-id)
  )
)

(define-public (fund-loan (loan-id uint) (amount uint))
  (let
    (
      (loan (unwrap! (map-get? loan-requests { loan-id: loan-id }) err-not-found))
      (syndicate (default-to
        { total-funded: u0, lender-count: u0, disbursement-block: u0, maturity-block: u0, total-repaid: u0, is-defaulted: false }
        (map-get? loan-syndicates { loan-id: loan-id })))
      (new-total (+ (get total-funded syndicate) amount))
      (share-pct (/ (* amount u100) (get amount-requested loan)))
    )
    (asserts! (not (get is-funded loan)) err-already-funded)
    (asserts! (<= new-total (get amount-requested loan)) err-insufficient-funds)
    
    ;; Record lender position
    (map-set lender-positions
      { loan-id: loan-id, lender: tx-sender }
      {
        amount-invested: amount,
        share-percentage: share-pct,
        returns-claimed: u0,
        investment-block: stacks-block-height
      }
    )
    
    ;; Update syndicate
    (map-set loan-syndicates
      { loan-id: loan-id }
      (merge syndicate {
        total-funded: new-total,
        lender-count: (+ (get lender-count syndicate) u1)
      })
    )
    
    ;; Check if fully funded
    (if (is-eq new-total (get amount-requested loan))
      (begin
        (map-set loan-requests
          { loan-id: loan-id }
          (merge loan { is-funded: true, is-active: true })
        )
        (map-set loan-syndicates
          { loan-id: loan-id }
          (merge syndicate {
            disbursement-block: stacks-block-height,
            maturity-block: (+ stacks-block-height (get duration-blocks loan))
          })
        )
        (ok true)
      )
      (ok false)
    )
  )
)

(define-public (make-repayment (loan-id uint) (amount uint))
  (let
    (
      (loan (unwrap! (map-get? loan-requests { loan-id: loan-id }) err-not-found))
      (syndicate (unwrap! (map-get? loan-syndicates { loan-id: loan-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
    (asserts! (get is-active loan) err-loan-active)
    (asserts! (not (get is-defaulted syndicate)) err-default)
    
    (map-set loan-syndicates
      { loan-id: loan-id }
      (merge syndicate { total-repaid: (+ (get total-repaid syndicate) amount) })
    )
    
    ;; Check if fully repaid
    (let
      (
        (total-owed (+ (get amount-requested loan) (/ (* (get amount-requested loan) (get interest-rate loan)) u100)))
        (new-repaid (+ (get total-repaid syndicate) amount))
      )
      (if (>= new-repaid total-owed)
        (map-set loan-requests
          { loan-id: loan-id }
          (merge loan { is-active: false })
        )
        true
      )
    )
    (ok true)
  )
)

(define-public (claim-returns (loan-id uint))
  (let
    (
      (position (unwrap! (map-get? lender-positions { loan-id: loan-id, lender: tx-sender }) err-not-found))
      (returns (unwrap! (calculate-returns loan-id tx-sender) err-not-found))
    )
    (asserts! (> returns u0) err-insufficient-funds)
    
    (map-set lender-positions
      { loan-id: loan-id, lender: tx-sender }
      (merge position { returns-claimed: (+ (get returns-claimed position) returns) })
    )
    
    (ok returns)
  )
)

(define-public (mark-default (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loan-requests { loan-id: loan-id }) err-not-found))
      (syndicate (unwrap! (map-get? loan-syndicates { loan-id: loan-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> stacks-block-height (get maturity-block syndicate)) err-loan-active)
    
    (map-set loan-syndicates
      { loan-id: loan-id }
      (merge syndicate { is-defaulted: true })
    )
    
    ;; Update borrower history
    (let
      (
        (borrower-hist (unwrap! (map-get? borrower-history { borrower: (get borrower loan) }) err-not-found))
      )
      (map-set borrower-history
        { borrower: (get borrower loan) }
        (merge borrower-hist {
          defaulted-loans: (+ (get defaulted-loans borrower-hist) u1),
          credit-score: (- (get credit-score borrower-hist) u20)
        })
      )
    )
    (ok true)
  )
)

(define-public (contribute-to-pool (amount uint))
  (let
    (
      (lender-data (default-to
        { total-invested: u0, total-returns: u0, active-investments: u0 }
        (map-get? lender-pool { lender: tx-sender })))
    )
    (map-set lender-pool
      { lender: tx-sender }
      (merge lender-data { total-invested: (+ (get total-invested lender-data) amount) })
    )
    (var-set total-pool-balance (+ (var-get total-pool-balance) amount))
    (ok true)
  )
)

;; title: lending-syndicate-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

