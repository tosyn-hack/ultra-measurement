;; Ultra-Measurement Platform Smart Contract
;; Decentralized Social Impact Verification Platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-not-verified (err u107))
(define-constant err-invalid-status (err u108))

;; Data Variables
(define-data-var next-ipt-id uint u1)
(define-data-var next-org-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-validator-stake uint u100000000) ;; 100 tokens (assuming 6 decimals)
(define-data-var governance-token-supply uint u1000000000000) ;; 1M tokens

;; Data Maps

;; Organizations registry
(define-map organizations
  uint
  {
    address: principal,
    name: (string-ascii 100),
    verified: bool,
    total-impact-value: uint,
    reputation-score: uint
  }
)

(define-map org-by-address principal uint)

;; Impact Proof Tokens (IPTs)
(define-map impact-proof-tokens
  uint
  {
    org-id: uint,
    impact-category: (string-ascii 50),
    description: (string-ascii 500),
    impact-value: uint,
    verification-status: (string-ascii 20),
    created-at: uint,
    verified-at: (optional uint),
    price: uint,
    data-sources: (list 5 (string-ascii 100))
  }
)

;; Validators
(define-map validators
  principal
  {
    staked-amount: uint,
    reputation: uint,
    total-validations: uint,
    active: bool
  }
)

;; Auditors
(define-map auditors
  principal
  {
    approved: bool,
    specialization: (string-ascii 50),
    total-audits: uint,
    reputation: uint
  }
)

;; Verification votes
(define-map verification-votes
  { ipt-id: uint, validator: principal }
  { vote: bool, stake-amount: uint }
)

;; Governance token balances
(define-map governance-balances principal uint)

;; IPT ownership
(define-map ipt-ownership
  { ipt-id: uint, owner: principal }
  bool
)

;; Read-only functions

(define-read-only (get-organization (org-id uint))
  (map-get? organizations org-id)
)

(define-read-only (get-org-by-address (address principal))
  (map-get? org-by-address address)
)

(define-read-only (get-ipt (ipt-id uint))
  (map-get? impact-proof-tokens ipt-id)
)

(define-read-only (get-validator (address principal))
  (map-get? validators address)
)

(define-read-only (get-auditor (address principal))
  (map-get? auditors address)
)

(define-read-only (get-governance-balance (address principal))
  (default-to u0 (map-get? governance-balances address))
)

(define-read-only (owns-ipt (ipt-id uint) (owner principal))
  (default-to false (map-get? ipt-ownership { ipt-id: ipt-id, owner: owner }))
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

;; Public functions

;; Register organization
(define-public (register-organization (name (string-ascii 100)))
  (let
    (
      (org-id (var-get next-org-id))
      (existing-org (map-get? org-by-address tx-sender))
    )
    (asserts! (is-none existing-org) err-already-exists)
    (map-set organizations org-id
      {
        address: tx-sender,
        name: name,
        verified: false,
        total-impact-value: u0,
        reputation-score: u50
      }
    )
    (map-set org-by-address tx-sender org-id)
    (var-set next-org-id (+ org-id u1))
    (ok org-id)
  )
)

;; Create Impact Proof Token
(define-public (create-ipt 
  (impact-category (string-ascii 50))
  (description (string-ascii 500))
  (impact-value uint)
  (price uint)
  (data-sources (list 5 (string-ascii 100)))
)
  (let
    (
      (ipt-id (var-get next-ipt-id))
      (org-id-opt (map-get? org-by-address tx-sender))
    )
    (asserts! (is-some org-id-opt) err-unauthorized)
    (let ((org-id (unwrap! org-id-opt err-unauthorized)))
      (map-set impact-proof-tokens ipt-id
        {
          org-id: org-id,
          impact-category: impact-category,
          description: description,
          impact-value: impact-value,
          verification-status: "pending",
          created-at: block-height,
          verified-at: none,
          price: price,
          data-sources: data-sources
        }
      )
      (map-set ipt-ownership { ipt-id: ipt-id, owner: tx-sender } true)
      (var-set next-ipt-id (+ ipt-id u1))
      (ok ipt-id)
    )
  )
)

;; Register as validator
(define-public (register-validator (stake-amount uint))
  (let
    (
      (min-stake (var-get min-validator-stake))
    )
    (asserts! (>= stake-amount min-stake) err-invalid-amount)
    (map-set validators tx-sender
      {
        staked-amount: stake-amount,
        reputation: u50,
        total-validations: u0,
        active: true
      }
    )
    (ok true)
  )
)

;; Register as auditor (only contract owner can approve)
(define-public (approve-auditor (auditor-address principal) (specialization (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set auditors auditor-address
      {
        approved: true,
        specialization: specialization,
        total-audits: u0,
        reputation: u100
      }
    )
    (ok true)
  )
)

;; Validator votes on IPT
(define-public (vote-on-ipt (ipt-id uint) (vote bool) (stake-amount uint))
  (let
    (
      (validator-data (unwrap! (map-get? validators tx-sender) err-unauthorized))
      (ipt-data (unwrap! (map-get? impact-proof-tokens ipt-id) err-not-found))
    )
    (asserts! (get active validator-data) err-unauthorized)
    (asserts! (<= stake-amount (get staked-amount validator-data)) err-insufficient-balance)
    (map-set verification-votes
      { ipt-id: ipt-id, validator: tx-sender }
      { vote: vote, stake-amount: stake-amount }
    )
    (ok true)
  )
)

;; Auditor final verification
(define-public (auditor-verify-ipt (ipt-id uint) (approved bool))
  (let
    (
      (auditor-data (unwrap! (map-get? auditors tx-sender) err-unauthorized))
      (ipt-data (unwrap! (map-get? impact-proof-tokens ipt-id) err-not-found))
    )
    (asserts! (get approved auditor-data) err-unauthorized)
    (asserts! (is-eq (get verification-status ipt-data) "pending") err-already-verified)
    (map-set impact-proof-tokens ipt-id
      (merge ipt-data {
        verification-status: (if approved "verified" "rejected"),
        verified-at: (some block-height)
      })
    )
    (map-set auditors tx-sender
      (merge auditor-data {
        total-audits: (+ (get total-audits auditor-data) u1)
      })
    )
    (ok approved)
  )
)

;; Purchase IPT
(define-public (purchase-ipt (ipt-id uint) (payment uint))
  (let
    (
      (ipt-data (unwrap! (map-get? impact-proof-tokens ipt-id) err-not-found))
      (org-data (unwrap! (map-get? organizations (get org-id ipt-data)) err-not-found))
    )
    (asserts! (is-eq (get verification-status ipt-data) "verified") err-not-verified)
    (asserts! (>= payment (get price ipt-data)) err-invalid-amount)
    
    ;; Calculate fees
    (let
      (
        (platform-fee (/ (* payment (var-get platform-fee-percentage)) u100))
        (org-payment (- payment platform-fee))
      )
      ;; Transfer ownership
      (map-delete ipt-ownership { ipt-id: ipt-id, owner: (get address org-data) })
      (map-set ipt-ownership { ipt-id: ipt-id, owner: tx-sender } true)
      
      ;; Update organization stats
      (map-set organizations (get org-id ipt-data)
        (merge org-data {
          total-impact-value: (+ (get total-impact-value org-data) (get impact-value ipt-data))
        })
      )
      (ok { org-payment: org-payment, platform-fee: platform-fee })
    )
  )
)

;; Mint governance tokens (only owner)
(define-public (mint-governance-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let
      (
        (current-balance (get-governance-balance recipient))
      )
      (map-set governance-balances recipient (+ current-balance amount))
      (ok true)
    )
  )
)

;; Update platform fee (only owner)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Initialize contract
(define-private (initialize)
  (begin
    (var-set next-ipt-id u1)
    (var-set next-org-id u1)
    true
  )
)

;; Call initialize on deployment
(initialize)