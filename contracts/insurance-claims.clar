;; Health Insurance Claims Smart Contract
;; Automated claims processing based on verified medical records

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-policy-inactive (err u106))
(define-constant err-policy-expired (err u107))
(define-constant err-claim-already-processed (err u108))
(define-constant err-insufficient-verifications (err u109))
(define-constant err-exceeds-coverage (err u110))
(define-constant err-invalid-status (err u111))
(define-constant err-premium-overdue (err u112))
(define-constant err-medical-record-not-verified (err u113))
(define-constant err-deductible-not-met (err u114))
(define-constant err-contract-paused (err u115))

;; Data Variables
(define-data-var policy-counter uint u0)
(define-data-var claim-counter uint u0)
(define-data-var medical-record-counter uint u0)
(define-data-var contract-paused bool false)
(define-data-var minimum-verifications uint u2)
(define-data-var max-claim-processing-days uint u30)

;; Data Maps
(define-map policies
  { policy-id: uint }
  {
    policyholder: principal,
    coverage-limit: uint,
    annual-max-payout: uint,
    deductible: uint,
    copay-percentage: uint,
    premium-amount: uint,
    premium-frequency: uint,
    last-premium-paid: uint,
    next-premium-due: uint,
    policy-start: uint,
    policy-end: uint,
    total-claims-paid: uint,
    annual-claims-paid: uint,
    policy-year: uint,
    status: (string-ascii 20),
    balance: uint
  }
)

(define-map medical-records
  { record-id: uint }
  {
    patient: principal,
    provider: principal,
    treatment-date: uint,
    treatment-type: (string-ascii 100),
    diagnosis-code: (string-ascii 50),
    treatment-cost: uint,
    record-hash: (buff 32),
    submitted-at: uint,
    verifications: uint,
    verified: bool,
    verifier-list: (list 10 principal)
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    record-id: uint,
    claim-amount: uint,
    approved-amount: uint,
    submitted-at: uint,
    processed-at: uint,
    status: (string-ascii 20),
    rejection-reason: (string-ascii 200),
    paid-to: principal
  }
)

(define-map verifiers
  { verifier: principal }
  {
    verifier-type: (string-ascii 50),
    active: bool,
    verifications-count: uint,
    registered-at: uint
  }
)

(define-map policy-holders
  { holder: principal }
  {
    policy-ids: (list 10 uint),
    total-premiums-paid: uint,
    total-claims-received: uint,
    member-since: uint
  }
)

(define-map record-verifications
  { record-id: uint, verifier: principal }
  { verified: bool, verified-at: uint, notes: (string-ascii 200) }
)

(define-map claim-approvals
  { claim-id: uint, approver: principal }
  { approved: bool, approved-at: uint, amount: uint }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (and 
      (is-eq (get status policy) "active")
      (>= stacks-block-height (get policy-start policy))
      (<= stacks-block-height (get policy-end policy))
      (<= (get next-premium-due policy) (+ stacks-block-height u1440))
    )
    false
  )
)

(define-private (calculate-payout (treatment-cost uint) (deductible uint) (copay-percentage uint) (coverage-limit uint))
  (let
    (
      (amount-after-deductible (if (> treatment-cost deductible) (- treatment-cost deductible) u0))
      (copay-amount (/ (* amount-after-deductible copay-percentage) u100))
      (insurance-pays (- amount-after-deductible copay-amount))
      (final-payout (if (> insurance-pays coverage-limit) coverage-limit insurance-pays))
    )
    final-payout
  )
)

(define-private (is-verifier-authorized (verifier principal))
  (match (map-get? verifiers { verifier: verifier })
    verifier-data (get active verifier-data)
    false
  )
)

(define-private (check-annual-limit (policy-id uint) (payout-amount uint))
  (match (map-get? policies { policy-id: policy-id })
    policy
      (let
        (
          (current-year-total (get annual-claims-paid policy))
          (annual-max (get annual-max-payout policy))
          (new-total (+ current-year-total payout-amount))
        )
        (<= new-total annual-max)
      )
    false
  )
)

;; Public Functions - Policy Management
(define-public (create-policy 
    (coverage-limit uint)
    (annual-max-payout uint)
    (deductible uint)
    (copay-percentage uint)
    (premium-amount uint)
    (premium-frequency uint)
    (policy-duration uint)
  )
  (let
    (
      (policy-id (+ (var-get policy-counter) u1))
      (policy-start stacks-block-height)
      (policy-end (+ stacks-block-height policy-duration))
      (next-premium-due (+ stacks-block-height premium-frequency))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (> coverage-limit u0) err-invalid-amount)
    (asserts! (> annual-max-payout u0) err-invalid-amount)
    (asserts! (< copay-percentage u100) err-invalid-amount)
    
    (map-set policies
      { policy-id: policy-id }
      {
        policyholder: tx-sender,
        coverage-limit: coverage-limit,
        annual-max-payout: annual-max-payout,
        deductible: deductible,
        copay-percentage: copay-percentage,
        premium-amount: premium-amount,
        premium-frequency: premium-frequency,
        last-premium-paid: stacks-block-height,
        next-premium-due: next-premium-due,
        policy-start: policy-start,
        policy-end: policy-end,
        total-claims-paid: u0,
        annual-claims-paid: u0,
        policy-year: u1,
        status: "active",
        balance: u0
      }
    )
    
    (match (map-get? policy-holders { holder: tx-sender })
      holder-data
        (map-set policy-holders
          { holder: tx-sender }
          (merge holder-data { policy-ids: (unwrap-panic (as-max-len? (append (get policy-ids holder-data) policy-id) u10)) })
        )
      (map-set policy-holders
        { holder: tx-sender }
        {
          policy-ids: (list policy-id),
          total-premiums-paid: u0,
          total-claims-received: u0,
          member-since: stacks-block-height
        }
      )
    )
    
    (var-set policy-counter policy-id)
    (ok policy-id)
  )
)

(define-public (pay-premium (policy-id uint) (amount uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (>= amount (get premium-amount policy)) err-invalid-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy {
        last-premium-paid: stacks-block-height,
        next-premium-due: (+ stacks-block-height (get premium-frequency policy)),
        balance: (+ (get balance policy) amount)
      })
    )
    
    (match (map-get? policy-holders { holder: tx-sender })
      holder-data
        (map-set policy-holders
          { holder: tx-sender }
          (merge holder-data { 
            total-premiums-paid: (+ (get total-premiums-paid holder-data) amount)
          })
        )
      true
    )
    
    (ok true)
  )
)

;; Public Functions - Medical Records
(define-public (submit-medical-record
    (provider principal)
    (treatment-date uint)
    (treatment-type (string-ascii 100))
    (diagnosis-code (string-ascii 50))
    (treatment-cost uint)
    (record-hash (buff 32))
  )
  (let
    (
      (record-id (+ (var-get medical-record-counter) u1))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (> treatment-cost u0) err-invalid-amount)
    
    (map-set medical-records
      { record-id: record-id }
      {
        patient: tx-sender,
        provider: provider,
        treatment-date: treatment-date,
        treatment-type: treatment-type,
        diagnosis-code: diagnosis-code,
        treatment-cost: treatment-cost,
        record-hash: record-hash,
        submitted-at: stacks-block-height,
        verifications: u0,
        verified: false,
        verifier-list: (list)
      }
    )
    
    (var-set medical-record-counter record-id)
    (ok record-id)
  )
)

(define-public (verify-medical-record (record-id uint) (notes (string-ascii 200)))
  (let
    (
      (record (unwrap! (map-get? medical-records { record-id: record-id }) err-not-found))
      (verification-count (+ (get verifications record) u1))
      (min-verifications (var-get minimum-verifications))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-verifier-authorized tx-sender) err-unauthorized)
    (asserts! (is-none (map-get? record-verifications { record-id: record-id, verifier: tx-sender })) err-already-exists)
    
    (map-set record-verifications
      { record-id: record-id, verifier: tx-sender }
      { verified: true, verified-at: stacks-block-height, notes: notes }
    )
    
    (map-set medical-records
      { record-id: record-id }
      (merge record {
        verifications: verification-count,
        verified: (>= verification-count min-verifications),
        verifier-list: (unwrap-panic (as-max-len? (append (get verifier-list record) tx-sender) u10))
      })
    )
    
    (match (map-get? verifiers { verifier: tx-sender })
      verifier-data
        (map-set verifiers
          { verifier: tx-sender }
          (merge verifier-data { verifications-count: (+ (get verifications-count verifier-data) u1) })
        )
      true
    )
    
    (ok verification-count)
  )
)

;; Public Functions - Claims Processing
(define-public (submit-claim (policy-id uint) (record-id uint))
  (let
    (
      (claim-id (+ (var-get claim-counter) u1))
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
      (record (unwrap! (map-get? medical-records { record-id: record-id }) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (is-eq tx-sender (get patient record)) err-unauthorized)
    (asserts! (is-policy-active policy-id) err-policy-inactive)
    (asserts! (get verified record) err-medical-record-not-verified)
    
    (let
      (
        (payout (calculate-payout 
          (get treatment-cost record)
          (get deductible policy)
          (get copay-percentage policy)
          (get coverage-limit policy)
        ))
      )
      (asserts! (> payout u0) err-deductible-not-met)
      (asserts! (check-annual-limit policy-id payout) err-exceeds-coverage)
      
      (map-set claims
        { claim-id: claim-id }
        {
          policy-id: policy-id,
          claimant: tx-sender,
          record-id: record-id,
          claim-amount: (get treatment-cost record),
          approved-amount: payout,
          submitted-at: stacks-block-height,
          processed-at: u0,
          status: "pending",
          rejection-reason: "",
          paid-to: tx-sender
        }
      )
      
      (var-set claim-counter claim-id)
      (ok claim-id)
    )
  )
)

(define-public (approve-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
      (policy (unwrap! (map-get? policies { policy-id: (get policy-id claim) }) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-verifier-authorized tx-sender) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-claim-already-processed)
    (asserts! (>= (get balance policy) (get approved-amount claim)) err-insufficient-balance)
    
    (map-set claim-approvals
      { claim-id: claim-id, approver: tx-sender }
      { approved: true, approved-at: stacks-block-height, amount: (get approved-amount claim) }
    )
    
    (try! (as-contract (stx-transfer? (get approved-amount claim) tx-sender (get paid-to claim))))
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim {
        status: "approved",
        processed-at: stacks-block-height
      })
    )
    
    (map-set policies
      { policy-id: (get policy-id claim) }
      (merge policy {
        balance: (- (get balance policy) (get approved-amount claim)),
        total-claims-paid: (+ (get total-claims-paid policy) (get approved-amount claim)),
        annual-claims-paid: (+ (get annual-claims-paid policy) (get approved-amount claim))
      })
    )
    
    (match (map-get? policy-holders { holder: (get claimant claim) })
      holder-data
        (map-set policy-holders
          { holder: (get claimant claim) }
          (merge holder-data { 
            total-claims-received: (+ (get total-claims-received holder-data) (get approved-amount claim))
          })
        )
      true
    )
    
    (ok true)
  )
)

(define-public (reject-claim (claim-id uint) (reason (string-ascii 200)))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-verifier-authorized tx-sender) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-claim-already-processed)
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim {
        status: "rejected",
        processed-at: stacks-block-height,
        rejection-reason: reason
      })
    )
    
    (ok true)
  )
)

;; Public Functions - Verifier Management
(define-public (register-verifier (verifier principal) (verifier-type (string-ascii 50)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (is-none (map-get? verifiers { verifier: verifier })) err-already-exists)
    
    (map-set verifiers
      { verifier: verifier }
      {
        verifier-type: verifier-type,
        active: true,
        verifications-count: u0,
        registered-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (deactivate-verifier (verifier principal))
  (let
    (
      (verifier-data (unwrap! (map-get? verifiers { verifier: verifier }) err-not-found))
    )
    (asserts! (is-contract-owner) err-owner-only)
    
    (map-set verifiers
      { verifier: verifier }
      (merge verifier-data { active: false })
    )
    
    (ok true)
  )
)

;; Public Functions - Administrative
(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-contract-owner) err-owner-only)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { status: new-status })
    )
    
    (ok true)
  )
)

(define-public (set-minimum-verifications (new-minimum uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> new-minimum u0) err-invalid-amount)
    (var-set minimum-verifications new-minimum)
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (resume-contract)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-policy (policy-id uint))
  (ok (map-get? policies { policy-id: policy-id }))
)

(define-read-only (get-medical-record (record-id uint))
  (ok (map-get? medical-records { record-id: record-id }))
)

(define-read-only (get-claim (claim-id uint))
  (ok (map-get? claims { claim-id: claim-id }))
)

(define-read-only (get-verifier (verifier principal))
  (ok (map-get? verifiers { verifier: verifier }))
)

(define-read-only (get-policy-holder (holder principal))
  (ok (map-get? policy-holders { holder: holder }))
)

(define-read-only (get-record-verification (record-id uint) (verifier principal))
  (ok (map-get? record-verifications { record-id: record-id, verifier: verifier }))
)

(define-read-only (get-claim-approval (claim-id uint) (approver principal))
  (ok (map-get? claim-approvals { claim-id: claim-id, approver: approver }))
)

(define-read-only (get-contract-stats)
  (ok {
    total-policies: (var-get policy-counter),
    total-claims: (var-get claim-counter),
    total-medical-records: (var-get medical-record-counter),
    contract-paused: (var-get contract-paused),
    minimum-verifications: (var-get minimum-verifications)
  })
)

(define-read-only (is-policy-holder (holder principal) (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (ok (is-eq (get policyholder policy) holder))
    err-not-found
  )
)

;; title: insurance-claims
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

