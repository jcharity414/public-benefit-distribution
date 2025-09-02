
;; title: eligibility-verification
;; version: 1.0.0
;; summary: Eligibility verification system for public benefits
;; description: Smart contract for verifying citizen eligibility and preventing fraud

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ALREADY-VERIFIED (err u101))
(define-constant ERR-NOT-VERIFIED (err u102))
(define-constant ERR-INVALID-CRITERIA (err u103))
(define-constant ERR-VERIFICATION-EXPIRED (err u104))

;; Data variables
(define-data-var contract-admin principal tx-sender)
(define-data-var verification-period uint u2160) ;; ~90 days in blocks

;; Data maps
(define-map citizens 
  principal 
  {
    verified: bool,
    verification-block: uint,
    income-level: uint,
    family-size: uint,
    disabled: bool,
    age: uint,
    fraud-flags: uint
  }
)

(define-map verifiers principal bool)

(define-map eligibility-criteria
  uint ;; criteria-id
  {
    max-income: uint,
    min-age: uint,
    max-age: uint,
    family-size-factor: uint,
    disabled-eligible: bool
  }
)

;; Public functions
(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (var-set contract-admin new-admin))
  )
)

(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (map-set verifiers verifier true))
  )
)

(define-public (remove-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (map-delete verifiers verifier))
  )
)

(define-public (set-criteria (criteria-id uint) (max-income uint) (min-age uint) (max-age uint) (family-factor uint) (disabled-eligible bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (ok (map-set eligibility-criteria criteria-id
      {
        max-income: max-income,
        min-age: min-age,
        max-age: max-age,
        family-size-factor: family-factor,
        disabled-eligible: disabled-eligible
      }
    ))
  )
)

(define-public (verify-citizen (citizen principal) (income uint) (family-size uint) (age uint) (disabled bool))
  (let
    (
      (verifier-authorized (default-to false (map-get? verifiers tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or verifier-authorized is-admin) ERR-UNAUTHORIZED)
    (ok (map-set citizens citizen
      {
        verified: true,
        verification-block: stacks-block-height,
        income-level: income,
        family-size: family-size,
        disabled: disabled,
        age: age,
        fraud-flags: u0
      }
    ))
  )
)

(define-public (flag-fraud (citizen principal) (flags uint))
  (let
    (
      (citizen-data (unwrap! (map-get? citizens citizen) ERR-NOT-VERIFIED))
      (verifier-authorized (default-to false (map-get? verifiers tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or verifier-authorized is-admin) ERR-UNAUTHORIZED)
    (ok (map-set citizens citizen
      (merge citizen-data { fraud-flags: flags })
    ))
  )
)

(define-public (revoke-verification (citizen principal))
  (let
    (
      (citizen-data (unwrap! (map-get? citizens citizen) ERR-NOT-VERIFIED))
      (verifier-authorized (default-to false (map-get? verifiers tx-sender)))
      (is-admin (is-eq tx-sender (var-get contract-admin)))
    )
    (asserts! (or verifier-authorized is-admin) ERR-UNAUTHORIZED)
    (ok (map-set citizens citizen
      (merge citizen-data { verified: false })
    ))
  )
)

;; Read-only functions
(define-read-only (is-verified (citizen principal))
  (let
    (
      (citizen-data (map-get? citizens citizen))
    )
    (match citizen-data
      data 
        (and 
          (get verified data)
          (< (- stacks-block-height (get verification-block data)) (var-get verification-period))
          (is-eq (get fraud-flags data) u0)
        )
      false
    )
  )
)

(define-read-only (check-eligibility (citizen principal) (criteria-id uint))
  (let
    (
      (citizen-data (unwrap! (map-get? citizens citizen) (err "Citizen not found")))
      (criteria (unwrap! (map-get? eligibility-criteria criteria-id) (err "Criteria not found")))
    )
    (ok (and
      (get verified citizen-data)
      (<= (get income-level citizen-data) (get max-income criteria))
      (>= (get age citizen-data) (get min-age criteria))
      (<= (get age citizen-data) (get max-age criteria))
      (is-eq (get fraud-flags citizen-data) u0)
      (or (not (get disabled citizen-data)) (get disabled-eligible criteria))
    ))
  )
)

(define-read-only (get-citizen-data (citizen principal))
  (map-get? citizens citizen)
)

(define-read-only (get-criteria (criteria-id uint))
  (map-get? eligibility-criteria criteria-id)
)

(define-read-only (is-verifier (verifier principal))
  (default-to false (map-get? verifiers verifier))
)

(define-read-only (get-admin)
  (var-get contract-admin)
)

