;; title: adaptive-payment-and-forgiveness-calculator
;; version: 1.0.0
;; summary: Calculates adaptive loan payments and tracks forgiveness progress
;; description: Automatically adjusts loan payments based on income changes and tracks progress 
;; toward various forgiveness programs with transparent calculations and timeline projections

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-amount (err u203))
(define-constant err-invalid-rate (err u204))
(define-constant err-loan-not-active (err u205))
(define-constant err-already-forgiven (err u206))
(define-constant err-invalid-program (err u207))

;; Repayment plan constants
(define-constant plan-standard u1)
(define-constant plan-income-driven u2)
(define-constant plan-public-service u3)
(define-constant plan-graduated u4)

;; Forgiveness program constants
(define-constant program-public-service u1)
(define-constant program-teacher u2)
(define-constant program-income-based u3)
(define-constant program-disability u4)
(define-constant program-closed-school u5)

;; Payment status constants
(define-constant status-current u1)
(define-constant status-deferred u2)
(define-constant status-forbearance u3)
(define-constant status-default u4)

;; data vars
(define-data-var total-loans uint u0)
(define-data-var base-payment-percentage uint u10)
(define-data-var public-service-months-required uint u120)
(define-data-var income-based-months-required uint u240)

;; data maps
(define-map loan-accounts
  principal
  {
    principal-balance: uint,
    interest-rate: uint,
    origination-date: uint,
    monthly-payment: uint,
    repayment-plan: uint,
    payment-status: uint,
    total-paid: uint,
    is-active: bool
  }
)

(define-map payment-history
  { borrower: principal, payment-id: uint }
  {
    payment-amount: uint,
    payment-date: uint,
    principal-portion: uint,
    interest-portion: uint,
    balance-after: uint
  }
)

(define-map forgiveness-tracking
  principal
  {
    program-type: uint,
    qualifying-payments: uint,
    required-payments: uint,
    enrolled-date: uint,
    certification-date: (optional uint),
    is-eligible: bool,
    amount-forgiven: uint
  }
)

(define-map payment-adjustments
  { borrower: principal, adjustment-id: uint }
  {
    previous-payment: uint,
    new-payment: uint,
    reason: (string-ascii 200),
    effective-date: uint,
    income-at-adjustment: uint
  }
)

(define-map deferment-records
  { borrower: principal, deferment-id: uint }
  {
    start-date: uint,
    end-date: (optional uint),
    reason: (string-ascii 200),
    interest-accrued: uint
  }
)

(define-map counseling-sessions
  { borrower: principal, session-id: uint }
  {
    session-date: uint,
    counselor: principal,
    topics: (string-ascii 300),
    recommendations: (string-ascii 500)
  }
)

(define-map borrower-counters
  principal
  { payment-count: uint, adjustment-count: uint, deferment-count: uint, session-count: uint }
)

(define-map repayment-options
  { borrower: principal, option-id: uint }
  {
    plan-type: uint,
    estimated-monthly: uint,
    estimated-total: uint,
    estimated-term: uint,
    income-requirement: uint
  }
)

;; Loan management functions
(define-public (create-loan-account
  (principal-amount uint)
  (interest-rate uint)
  (repayment-plan uint))
  (let
    (
      (borrower tx-sender)
    )
    (asserts! (is-none (map-get? loan-accounts borrower)) err-unauthorized)
    (asserts! (> principal-amount u0) err-invalid-amount)
    (asserts! (<= interest-rate u10000) err-invalid-rate)
    (asserts! (<= repayment-plan plan-graduated) err-invalid-program)
    (map-set loan-accounts borrower {
      principal-balance: principal-amount,
      interest-rate: interest-rate,
      origination-date: stacks-block-height,
      monthly-payment: (calculate-base-payment principal-amount interest-rate),
      repayment-plan: repayment-plan,
      payment-status: status-current,
      total-paid: u0,
      is-active: true
    })
    (map-set borrower-counters borrower {
      payment-count: u0,
      adjustment-count: u0,
      deferment-count: u0,
      session-count: u0
    })
    (var-set total-loans (+ (var-get total-loans) u1))
    (ok true)
  )
)

(define-public (make-payment (payment-amount uint))
  (let
    (
      (borrower tx-sender)
      (loan (unwrap! (map-get? loan-accounts borrower) err-not-found))
      (counters (unwrap! (map-get? borrower-counters borrower) err-not-found))
      (payment-id (get payment-count counters))
      (interest-portion (/ (* (get principal-balance loan) (get interest-rate loan)) u120000))
      (principal-portion (- payment-amount interest-portion))
      (new-balance (- (get principal-balance loan) principal-portion))
    )
    (asserts! (get is-active loan) err-loan-not-active)
    (asserts! (> payment-amount u0) err-invalid-amount)
    (map-set payment-history { borrower: borrower, payment-id: payment-id } {
      payment-amount: payment-amount,
      payment-date: stacks-block-height,
      principal-portion: principal-portion,
      interest-portion: interest-portion,
      balance-after: new-balance
    })
    (map-set loan-accounts borrower
      (merge loan {
        principal-balance: new-balance,
        total-paid: (+ (get total-paid loan) payment-amount)
      })
    )
    (map-set borrower-counters borrower
      (merge counters { payment-count: (+ payment-id u1) })
    )
    (unwrap-panic (update-forgiveness-progress borrower))
    (ok new-balance)
  )
)

(define-public (adjust-payment-based-on-income (annual-income uint))
  (let
    (
      (borrower tx-sender)
      (loan (unwrap! (map-get? loan-accounts borrower) err-not-found))
      (counters (unwrap! (map-get? borrower-counters borrower) err-not-found))
      (adjustment-id (get adjustment-count counters))
      (discretionary-income (if (> annual-income u30000) (- annual-income u30000) u0))
      (new-payment (/ (* discretionary-income (var-get base-payment-percentage)) u1200))
    )
    (asserts! (get is-active loan) err-loan-not-active)
    (asserts! (> annual-income u0) err-invalid-amount)
    (map-set payment-adjustments { borrower: borrower, adjustment-id: adjustment-id } {
      previous-payment: (get monthly-payment loan),
      new-payment: new-payment,
      reason: "Income-driven recalculation",
      effective-date: stacks-block-height,
      income-at-adjustment: annual-income
    })
    (map-set loan-accounts borrower
      (merge loan { monthly-payment: new-payment })
    )
    (map-set borrower-counters borrower
      (merge counters { adjustment-count: (+ adjustment-id u1) })
    )
    (ok new-payment)
  )
)

(define-public (request-deferment (reason (string-ascii 200)))
  (let
    (
      (borrower tx-sender)
      (loan (unwrap! (map-get? loan-accounts borrower) err-not-found))
      (counters (unwrap! (map-get? borrower-counters borrower) err-not-found))
      (deferment-id (get deferment-count counters))
    )
    (asserts! (get is-active loan) err-loan-not-active)
    (map-set deferment-records { borrower: borrower, deferment-id: deferment-id } {
      start-date: stacks-block-height,
      end-date: none,
      reason: reason,
      interest-accrued: u0
    })
    (map-set loan-accounts borrower
      (merge loan { payment-status: status-deferred })
    )
    (map-set borrower-counters borrower
      (merge counters { deferment-count: (+ deferment-id u1) })
    )
    (ok deferment-id)
  )
)

;; Forgiveness functions
(define-public (enroll-in-forgiveness-program (program-type uint))
  (let
    (
      (borrower tx-sender)
      (loan (unwrap! (map-get? loan-accounts borrower) err-not-found))
      (required-months (if (is-eq program-type program-public-service)
                          (var-get public-service-months-required)
                          (var-get income-based-months-required)))
    )
    (asserts! (get is-active loan) err-loan-not-active)
    (asserts! (<= program-type program-closed-school) err-invalid-program)
    (map-set forgiveness-tracking borrower {
      program-type: program-type,
      qualifying-payments: u0,
      required-payments: required-months,
      enrolled-date: stacks-block-height,
      certification-date: none,
      is-eligible: false,
      amount-forgiven: u0
    })
    (ok true)
  )
)

(define-public (certify-forgiveness-eligibility (borrower principal))
  (let
    (
      (certifier tx-sender)
      (tracking (unwrap! (map-get? forgiveness-tracking borrower) err-not-found))
    )
    (asserts! (is-eq certifier contract-owner) err-owner-only)
    (asserts! (>= (get qualifying-payments tracking) (get required-payments tracking)) err-unauthorized)
    (map-set forgiveness-tracking borrower
      (merge tracking {
        is-eligible: true,
        certification-date: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

(define-public (process-forgiveness)
  (let
    (
      (borrower tx-sender)
      (loan (unwrap! (map-get? loan-accounts borrower) err-not-found))
      (tracking (unwrap! (map-get? forgiveness-tracking borrower) err-not-found))
      (remaining-balance (get principal-balance loan))
    )
    (asserts! (get is-eligible tracking) err-unauthorized)
    (asserts! (is-eq (get amount-forgiven tracking) u0) err-already-forgiven)
    (map-set loan-accounts borrower
      (merge loan {
        principal-balance: u0,
        is-active: false
      })
    )
    (map-set forgiveness-tracking borrower
      (merge tracking { amount-forgiven: remaining-balance })
    )
    (ok remaining-balance)
  )
)

(define-public (record-counseling-session
  (borrower principal)
  (topics (string-ascii 300))
  (recommendations (string-ascii 500)))
  (let
    (
      (counselor tx-sender)
      (counters (unwrap! (map-get? borrower-counters borrower) err-not-found))
      (session-id (get session-count counters))
    )
    (map-set counseling-sessions { borrower: borrower, session-id: session-id } {
      session-date: stacks-block-height,
      counselor: counselor,
      topics: topics,
      recommendations: recommendations
    })
    (map-set borrower-counters borrower
      (merge counters { session-count: (+ session-id u1) })
    )
    (ok session-id)
  )
)

;; Private functions
(define-private (calculate-base-payment (principal uint) (rate uint))
  (/ (* principal rate) u120000)
)

(define-private (update-forgiveness-progress (borrower principal))
  (let
    (
      (tracking-opt (map-get? forgiveness-tracking borrower))
    )
    (match tracking-opt
      tracking
      (begin
        (map-set forgiveness-tracking borrower
          (merge tracking {
            qualifying-payments: (+ (get qualifying-payments tracking) u1)
          })
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Read-only functions
(define-read-only (get-loan-account (borrower principal))
  (ok (map-get? loan-accounts borrower))
)

(define-read-only (get-payment-record (borrower principal) (payment-id uint))
  (ok (map-get? payment-history { borrower: borrower, payment-id: payment-id }))
)

(define-read-only (get-forgiveness-status (borrower principal))
  (ok (map-get? forgiveness-tracking borrower))
)

(define-read-only (get-payment-adjustment (borrower principal) (adjustment-id uint))
  (ok (map-get? payment-adjustments { borrower: borrower, adjustment-id: adjustment-id }))
)

(define-read-only (get-deferment-record (borrower principal) (deferment-id uint))
  (ok (map-get? deferment-records { borrower: borrower, deferment-id: deferment-id }))
)

(define-read-only (get-counseling-session (borrower principal) (session-id uint))
  (ok (map-get? counseling-sessions { borrower: borrower, session-id: session-id }))
)

(define-read-only (get-borrower-counters (borrower principal))
  (ok (map-get? borrower-counters borrower))
)

(define-read-only (get-total-loans)
  (ok (var-get total-loans))
)

(define-read-only (calculate-monthly-payment (annual-income uint) (principal-balance uint))
  (let
    (
      (discretionary-income (if (> annual-income u30000) (- annual-income u30000) u0))
      (payment (/ (* discretionary-income (var-get base-payment-percentage)) u1200))
    )
    (ok payment)
  )
)

(define-read-only (get-forgiveness-progress-percentage (borrower principal))
  (match (map-get? forgiveness-tracking borrower)
    tracking
    (ok (/ (* (get qualifying-payments tracking) u100) (get required-payments tracking)))
    (ok u0)
  )
)
