
;; title: benefit-distribution
;; version: 1.0.0
;; summary: Benefit distribution and tracking system
;; description: Smart contract for distributing benefits and tracking payments

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-ELIGIBLE (err u201))
(define-constant ERR-ALREADY-CLAIMED (err u202))
(define-constant ERR-INSUFFICIENT-FUNDS (err u203))
(define-constant ERR-INVALID-AMOUNT (err u204))
(define-constant ERR-BENEFIT-NOT-FOUND (err u205))
(define-constant ERR-CLAIM-PERIOD-EXPIRED (err u206))

;; Data variables
(define-data-var contract-admin principal tx-sender)
(define-data-var eligibility-contract principal .eligibility-verification)
(define-data-var total-distributed uint u0)
(define-data-var benefit-counter uint u0)

;; Data maps
(define-map benefit-programs
  uint ;; program-id
  {
    name: (string-ascii 64),
    amount: uint,
    criteria-id: uint,
    active: bool,
    total-budget: uint,
    distributed: uint,
    claim-period-blocks: uint
  }
)

(define-map benefit-claims
  { program-id: uint, beneficiary: principal }
  {
    amount: uint,
    claim-block: uint,
    status: (string-ascii 20) ;; "pending", "approved", "rejected", "paid"
  }
)

(define-map citizen-benefits
  principal
  {
    total-received: uint,
    claim-count: uint,
    last-claim-block: uint
  }
)

(define-map authorized-distributors principal bool)

;; Public functions
(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (var-set contract-admin new-admin))
  )
)

(define-public (set-eligibility-contract (contract principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (var-set eligibility-contract contract))
  )
)

(define-public (add-distributor (distributor principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (map-set authorized-distributors distributor true))
  )
)

(define-public (create-benefit-program (name (string-ascii 64)) (amount uint) (criteria-id uint) (budget uint) (claim-period uint))
  (let
    (
      (program-id (+ (var-get benefit-counter) u1))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (var-set benefit-counter program-id)
    (ok (map-set benefit-programs program-id
      {
        name: name,
        amount: amount,
        criteria-id: criteria-id,
        active: true,
        total-budget: budget,
        distributed: u0,
        claim-period-blocks: claim-period
      }
    ))
  )
)

(define-public (claim-benefit (program-id uint))
  (let
    (
      (program (unwrap! (map-get? benefit-programs program-id) ERR-BENEFIT-NOT-FOUND))
      (existing-claim (map-get? benefit-claims { program-id: program-id, beneficiary: tx-sender }))
      (citizen-data (default-to { total-received: u0, claim-count: u0, last-claim-block: u0 } 
                                (map-get? citizen-benefits tx-sender)))
    )
    (asserts! (get active program) ERR-BENEFIT-NOT-FOUND)
    (asserts! (is-none existing-claim) ERR-ALREADY-CLAIMED)
    (asserts! (<= (+ (get distributed program) (get amount program)) (get total-budget program)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Check eligibility through external contract call would go here
    ;; For now, we'll create the claim as pending
    
    (map-set benefit-claims { program-id: program-id, beneficiary: tx-sender }
      {
        amount: (get amount program),
        claim-block: stacks-block-height,
        status: "pending"
      }
    )
    
    (ok program-id)
  )
)

(define-public (approve-claim (program-id uint) (beneficiary principal))
  (let
    (
      (claim-key { program-id: program-id, beneficiary: beneficiary })
      (claim (unwrap! (map-get? benefit-claims claim-key) ERR-BENEFIT-NOT-FOUND))
      (program (unwrap! (map-get? benefit-programs program-id) ERR-BENEFIT-NOT-FOUND))
      (is-distributor (default-to false (map-get? authorized-distributors tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or is-distributor is-admin) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim) "pending") ERR-ALREADY-CLAIMED)
    
    ;; Update claim status
    (map-set benefit-claims claim-key
      (merge claim { status: "approved" })
    )
    
    (ok true)
  )
)

(define-public (distribute-benefit (program-id uint) (beneficiary principal))
  (let
    (
      (claim-key { program-id: program-id, beneficiary: beneficiary })
      (claim (unwrap! (map-get? benefit-claims claim-key) ERR-BENEFIT-NOT-FOUND))
      (program (unwrap! (map-get? benefit-programs program-id) ERR-BENEFIT-NOT-FOUND))
      (citizen-data (default-to { total-received: u0, claim-count: u0, last-claim-block: u0 } 
                                (map-get? citizen-benefits beneficiary)))
      (is-distributor (default-to false (map-get? authorized-distributors tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or is-distributor is-admin) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim) "approved") ERR-NOT-ELIGIBLE)
    
    ;; Update claim status to paid
    (map-set benefit-claims claim-key
      (merge claim { status: "paid" })
    )
    
    ;; Update program statistics
    (map-set benefit-programs program-id
      (merge program { distributed: (+ (get distributed program) (get amount claim)) })
    )
    
    ;; Update citizen statistics
    (map-set citizen-benefits beneficiary
      {
        total-received: (+ (get total-received citizen-data) (get amount claim)),
        claim-count: (+ (get claim-count citizen-data) u1),
        last-claim-block: stacks-block-height
      }
    )
    
    ;; Update total distributed
    (var-set total-distributed (+ (var-get total-distributed) (get amount claim)))
    
    (ok (get amount claim))
  )
)

(define-public (reject-claim (program-id uint) (beneficiary principal))
  (let
    (
      (claim-key { program-id: program-id, beneficiary: beneficiary })
      (claim (unwrap! (map-get? benefit-claims claim-key) ERR-BENEFIT-NOT-FOUND))
      (is-distributor (default-to false (map-get? authorized-distributors tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or is-distributor is-admin) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim) "pending") ERR-ALREADY-CLAIMED)
    
    (map-set benefit-claims claim-key
      (merge claim { status: "rejected" })
    )
    
    (ok true)
  )
)

(define-public (deactivate-program (program-id uint))
  (let
    (
      (program (unwrap! (map-get? benefit-programs program-id) ERR-BENEFIT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (map-set benefit-programs program-id
      (merge program { active: false })
    ))
  )
)

;; Read-only functions
(define-read-only (get-program (program-id uint))
  (map-get? benefit-programs program-id)
)

(define-read-only (get-claim (program-id uint) (beneficiary principal))
  (map-get? benefit-claims { program-id: program-id, beneficiary: beneficiary })
)

(define-read-only (get-citizen-benefits (citizen principal))
  (map-get? citizen-benefits citizen)
)

(define-read-only (get-total-distributed)
  (var-get total-distributed)
)

(define-read-only (get-program-count)
  (var-get benefit-counter)
)

(define-read-only (is-distributor (distributor principal))
  (default-to false (map-get? authorized-distributors distributor))
)

(define-read-only (get-admin)
  (var-get contract-admin)
)

(define-read-only (get-eligibility-contract)
  (var-get eligibility-contract)
)

