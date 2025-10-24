;; title: borrower-income-and-employment-tracker
;; version: 1.0.0
;; summary: Tracks borrower income and employment status with fraud prevention
;; description: Monitors borrower employment status and income levels through integration 
;; with tax systems, employer reporting, and self-certification processes with fraud prevention measures

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-income (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-verification-failed (err u105))
(define-constant err-already-exists (err u106))

;; Employment status constants
(define-constant status-employed u1)
(define-constant status-unemployed u2)
(define-constant status-public-service u3)
(define-constant status-disabled u4)
(define-constant status-self-employed u5)

;; Verification status constants
(define-constant verification-pending u0)
(define-constant verification-verified u1)
(define-constant verification-rejected u2)

;; data vars
(define-data-var total-borrowers uint u0)
(define-data-var verification-threshold uint u50000)

;; data maps
(define-map borrower-profiles
  principal
  {
    annual-income: uint,
    employment-status: uint,
    employer-id: (optional (string-ascii 50)),
    start-date: uint,
    last-updated: uint,
    verification-status: uint,
    public-service-eligible: bool,
    disability-status: bool
  }
)

(define-map income-history
  { borrower: principal, entry-id: uint }
  {
    income-amount: uint,
    reported-date: uint,
    verification-method: (string-ascii 30),
    verified-by: (optional principal)
  }
)

(define-map employment-history
  { borrower: principal, job-id: uint }
  {
    employer-id: (string-ascii 50),
    position: (string-ascii 100),
    start-date: uint,
    end-date: (optional uint),
    employment-type: uint,
    is-public-service: bool
  }
)

(define-map borrower-entry-counts
  principal
  { income-entries: uint, employment-entries: uint }
)

(define-map unemployment-periods
  { borrower: principal, period-id: uint }
  {
    start-date: uint,
    end-date: (optional uint),
    reason: (string-ascii 200),
    benefits-received: bool
  }
)

(define-map family-status
  principal
  {
    dependents: uint,
    marital-status: (string-ascii 20),
    household-income: uint,
    last-updated: uint
  }
)

(define-map fraud-flags
  principal
  {
    flag-count: uint,
    last-flag-date: uint,
    is-suspended: bool,
    notes: (string-ascii 500)
  }
)

(define-map verifier-authorization
  principal
  bool
)

;; Authorization functions
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set verifier-authorization verifier true))
  )
)

(define-public (revoke-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete verifier-authorization verifier))
  )
)

;; Profile management functions
(define-public (register-borrower 
  (annual-income uint)
  (employment-status uint)
  (employer-id (optional (string-ascii 50)))
  (public-service bool)
  (disability bool))
  (let
    (
      (borrower tx-sender)
    )
    (asserts! (is-none (map-get? borrower-profiles borrower)) err-already-exists)
    (asserts! (<= employment-status status-self-employed) err-invalid-status)
    (asserts! (> annual-income u0) err-invalid-income)
    (map-set borrower-profiles borrower {
      annual-income: annual-income,
      employment-status: employment-status,
      employer-id: employer-id,
      start-date: stacks-block-height,
      last-updated: stacks-block-height,
      verification-status: verification-pending,
      public-service-eligible: public-service,
      disability-status: disability
    })
    (map-set borrower-entry-counts borrower { income-entries: u0, employment-entries: u0 })
    (var-set total-borrowers (+ (var-get total-borrowers) u1))
    (ok true)
  )
)

(define-public (update-income 
  (new-income uint)
  (verification-method (string-ascii 30)))
  (let
    (
      (borrower tx-sender)
      (profile (unwrap! (map-get? borrower-profiles borrower) err-not-found))
      (counts (unwrap! (map-get? borrower-entry-counts borrower) err-not-found))
      (entry-id (get income-entries counts))
    )
    (asserts! (> new-income u0) err-invalid-income)
    (map-set borrower-profiles borrower
      (merge profile {
        annual-income: new-income,
        last-updated: stacks-block-height,
        verification-status: verification-pending
      })
    )
    (map-set income-history { borrower: borrower, entry-id: entry-id } {
      income-amount: new-income,
      reported-date: stacks-block-height,
      verification-method: verification-method,
      verified-by: none
    })
    (map-set borrower-entry-counts borrower
      (merge counts { income-entries: (+ entry-id u1) })
    )
    (ok true)
  )
)

(define-public (update-employment-status 
  (new-status uint)
  (new-employer (optional (string-ascii 50))))
  (let
    (
      (borrower tx-sender)
      (profile (unwrap! (map-get? borrower-profiles borrower) err-not-found))
    )
    (asserts! (<= new-status status-self-employed) err-invalid-status)
    (map-set borrower-profiles borrower
      (merge profile {
        employment-status: new-status,
        employer-id: new-employer,
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

(define-public (add-employment-record
  (employer-id (string-ascii 50))
  (position (string-ascii 100))
  (start-date uint)
  (employment-type uint)
  (is-public-service bool))
  (let
    (
      (borrower tx-sender)
      (counts (unwrap! (map-get? borrower-entry-counts borrower) err-not-found))
      (job-id (get employment-entries counts))
    )
    (map-set employment-history { borrower: borrower, job-id: job-id } {
      employer-id: employer-id,
      position: position,
      start-date: start-date,
      end-date: none,
      employment-type: employment-type,
      is-public-service: is-public-service
    })
    (map-set borrower-entry-counts borrower
      (merge counts { employment-entries: (+ job-id u1) })
    )
    (ok job-id)
  )
)

(define-public (record-unemployment
  (start-date uint)
  (reason (string-ascii 200))
  (receiving-benefits bool))
  (let
    (
      (borrower tx-sender)
      (counts (unwrap! (map-get? borrower-entry-counts borrower) err-not-found))
      (period-id (get employment-entries counts))
    )
    (map-set unemployment-periods { borrower: borrower, period-id: period-id } {
      start-date: start-date,
      end-date: none,
      reason: reason,
      benefits-received: receiving-benefits
    })
    (ok period-id)
  )
)

(define-public (update-family-status
  (dependents uint)
  (marital-status (string-ascii 20))
  (household-income uint))
  (let
    (
      (borrower tx-sender)
    )
    (asserts! (is-some (map-get? borrower-profiles borrower)) err-not-found)
    (map-set family-status borrower {
      dependents: dependents,
      marital-status: marital-status,
      household-income: household-income,
      last-updated: stacks-block-height
    })
    (ok true)
  )
)

;; Verification functions
(define-public (verify-income
  (borrower principal)
  (entry-id uint)
  (approved bool))
  (let
    (
      (verifier tx-sender)
      (profile (unwrap! (map-get? borrower-profiles borrower) err-not-found))
      (income-entry (unwrap! (map-get? income-history { borrower: borrower, entry-id: entry-id }) err-not-found))
      (is-authorized (default-to false (map-get? verifier-authorization verifier)))
    )
    (asserts! is-authorized err-unauthorized)
    (map-set income-history { borrower: borrower, entry-id: entry-id }
      (merge income-entry { verified-by: (some verifier) })
    )
    (map-set borrower-profiles borrower
      (merge profile {
        verification-status: (if approved verification-verified verification-rejected)
      })
    )
    (ok true)
  )
)

(define-public (flag-for-fraud
  (borrower principal)
  (notes (string-ascii 500)))
  (let
    (
      (verifier tx-sender)
      (is-authorized (default-to false (map-get? verifier-authorization verifier)))
      (existing-flags (map-get? fraud-flags borrower))
      (current-count (default-to u0 (get flag-count existing-flags)))
    )
    (asserts! is-authorized err-unauthorized)
    (map-set fraud-flags borrower {
      flag-count: (+ current-count u1),
      last-flag-date: stacks-block-height,
      is-suspended: (>= (+ current-count u1) u3),
      notes: notes
    })
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-borrower-profile (borrower principal))
  (ok (map-get? borrower-profiles borrower))
)

(define-read-only (get-income-entry (borrower principal) (entry-id uint))
  (ok (map-get? income-history { borrower: borrower, entry-id: entry-id }))
)

(define-read-only (get-employment-record (borrower principal) (job-id uint))
  (ok (map-get? employment-history { borrower: borrower, job-id: job-id }))
)

(define-read-only (get-family-status (borrower principal))
  (ok (map-get? family-status borrower))
)

(define-read-only (get-fraud-flags (borrower principal))
  (ok (map-get? fraud-flags borrower))
)

(define-read-only (is-verifier (account principal))
  (ok (default-to false (map-get? verifier-authorization account)))
)

(define-read-only (get-total-borrowers)
  (ok (var-get total-borrowers))
)

(define-read-only (get-entry-counts (borrower principal))
  (ok (map-get? borrower-entry-counts borrower))
)
