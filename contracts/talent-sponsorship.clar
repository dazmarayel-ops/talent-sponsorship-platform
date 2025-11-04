;; Talent Sponsorship Platform Smart Contract
;; Enables transparent backing of creators and athletes with tokenized funding and profit sharing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-funding-closed (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-invalid-percentage (err u107))
(define-constant err-not-verified (err u108))
(define-constant err-paused (err u109))
(define-constant err-no-shares (err u110))
(define-constant err-calculation-error (err u111))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-sponsorship-amount uint u1000000) ;; 1 STX minimum
(define-data-var talent-id-nonce uint u0)
(define-data-var platform-paused bool false)
(define-data-var total-platform-revenue uint u0)
(define-data-var total-talents-registered uint u0)
(define-data-var total-sponsorships-count uint u0)

;; Data Maps

;; Talent profile storage
(define-map talents
  { talent-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    category: (string-ascii 30),
    verified: bool,
    funding-goal: uint,
    total-raised: uint,
    total-shares: uint,
    share-price: uint,
    funding-active: bool,
    total-revenue-deposited: uint,
    total-revenue-distributed: uint,
    created-at: uint,
    sponsor-count: uint
  }
)

;; Sponsorship records
(define-map sponsorships
  { sponsor: principal, talent-id: uint }
  {
    shares-owned: uint,
    total-invested: uint,
    total-claimed: uint,
    unclaimed-earnings: uint,
    joined-at: uint,
    last-claim-at: uint
  }
)

;; Talent owner lookup
(define-map talent-by-owner
  { owner: principal }
  { talent-id: uint }
)

;; Revenue distribution tracking
(define-map revenue-distributions
  { talent-id: uint, distribution-id: uint }
  {
    amount: uint,
    timestamp: uint,
    total-shares-at-distribution: uint
  }
)

;; Distribution nonce per talent
(define-map distribution-nonce
  { talent-id: uint }
  { nonce: uint }
)

;; Platform earnings by admin
(define-map platform-earnings
  { admin: principal }
  { total-earned: uint, withdrawn: uint }
)

;; Read-only functions

(define-read-only (get-talent-info (talent-id uint))
  (map-get? talents { talent-id: talent-id })
)

(define-read-only (get-sponsorship-info (sponsor principal) (talent-id uint))
  (map-get? sponsorships { sponsor: sponsor, talent-id: talent-id })
)

(define-read-only (get-talent-by-owner (owner principal))
  (map-get? talent-by-owner { owner: owner })
)

(define-read-only (get-platform-fee)
  (ok (var-get platform-fee-percentage))
)

(define-read-only (get-min-sponsorship)
  (ok (var-get min-sponsorship-amount))
)

(define-read-only (is-platform-paused)
  (ok (var-get platform-paused))
)

(define-read-only (get-platform-stats)
  (ok {
    total-revenue: (var-get total-platform-revenue),
    total-talents: (var-get total-talents-registered),
    total-sponsorships: (var-get total-sponsorships-count),
    platform-fee: (var-get platform-fee-percentage),
    paused: (var-get platform-paused)
  })
)

(define-read-only (calculate-ownership-percentage (sponsor principal) (talent-id uint))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (sponsorship-data (unwrap! (get-sponsorship-info sponsor talent-id) err-not-found))
      (total-shares (get total-shares talent-data))
      (owned-shares (get shares-owned sponsorship-data))
    )
    (if (is-eq total-shares u0)
      (ok u0)
      (ok (/ (* owned-shares u10000) total-shares)) ;; Returns percentage * 100 (e.g., 2500 = 25%)
    )
  )
)

(define-read-only (get-claimable-earnings (sponsor principal) (talent-id uint))
  (match (get-sponsorship-info sponsor talent-id)
    sponsorship-data (ok (get unclaimed-earnings sponsorship-data))
    err-not-found
  )
)

(define-read-only (get-distribution-info (talent-id uint) (distribution-id uint))
  (map-get? revenue-distributions { talent-id: talent-id, distribution-id: distribution-id })
)

(define-read-only (get-total-distributions (talent-id uint))
  (match (map-get? distribution-nonce { talent-id: talent-id })
    nonce-data (ok (get nonce nonce-data))
    (ok u0)
  )
)

;; Public functions

;; Register new talent profile
(define-public (register-talent (name (string-ascii 50)) (category (string-ascii 30)) (funding-goal uint) (share-price uint))
  (let
    (
      (new-talent-id (+ (var-get talent-id-nonce) u1))
      (caller tx-sender)
    )
    (asserts! (not (var-get platform-paused)) err-paused)
    (asserts! (is-none (get-talent-by-owner caller)) err-already-exists)
    (asserts! (> funding-goal u0) err-invalid-amount)
    (asserts! (> share-price u0) err-invalid-amount)
    
    (map-set talents
      { talent-id: new-talent-id }
      {
        owner: caller,
        name: name,
        category: category,
        verified: false,
        funding-goal: funding-goal,
        total-raised: u0,
        total-shares: u0,
        share-price: share-price,
        funding-active: true,
        total-revenue-deposited: u0,
        total-revenue-distributed: u0,
        created-at: stacks-block-height,
        sponsor-count: u0
      }
    )
    
    (map-set talent-by-owner
      { owner: caller }
      { talent-id: new-talent-id }
    )
    
    (map-set distribution-nonce
      { talent-id: new-talent-id }
      { nonce: u0 }
    )
    
    (var-set talent-id-nonce new-talent-id)
    (var-set total-talents-registered (+ (var-get total-talents-registered) u1))
    
    (ok new-talent-id)
  )
)

;; Sponsor a talent by purchasing shares
(define-public (sponsor-talent (talent-id uint) (amount uint))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (caller tx-sender)
      (share-price (get share-price talent-data))
      (shares-to-buy (/ amount share-price))
      (actual-cost (* shares-to-buy share-price))
      (existing-sponsorship (get-sponsorship-info caller talent-id))
    )
    (asserts! (not (var-get platform-paused)) err-paused)
    (asserts! (get funding-active talent-data) err-funding-closed)
    (asserts! (>= amount (var-get min-sponsorship-amount)) err-invalid-amount)
    (asserts! (> shares-to-buy u0) err-invalid-amount)
    
    ;; Transfer STX from sponsor to contract
    (try! (stx-transfer? actual-cost caller (as-contract tx-sender)))
    
    ;; Update or create sponsorship record
    (match existing-sponsorship
      sponsorship-data
      (map-set sponsorships
        { sponsor: caller, talent-id: talent-id }
        {
          shares-owned: (+ (get shares-owned sponsorship-data) shares-to-buy),
          total-invested: (+ (get total-invested sponsorship-data) actual-cost),
          total-claimed: (get total-claimed sponsorship-data),
          unclaimed-earnings: (get unclaimed-earnings sponsorship-data),
          joined-at: (get joined-at sponsorship-data),
          last-claim-at: (get last-claim-at sponsorship-data)
        }
      )
      ;; New sponsorship
      (begin
        (map-set sponsorships
          { sponsor: caller, talent-id: talent-id }
          {
            shares-owned: shares-to-buy,
            total-invested: actual-cost,
            total-claimed: u0,
            unclaimed-earnings: u0,
            joined-at: stacks-block-height,
            last-claim-at: u0
          }
        )
        (map-set talents
          { talent-id: talent-id }
          (merge talent-data { sponsor-count: (+ (get sponsor-count talent-data) u1) })
        )
        (var-set total-sponsorships-count (+ (var-get total-sponsorships-count) u1))
      )
    )
    
    ;; Update talent data
    (map-set talents
      { talent-id: talent-id }
      (merge talent-data {
        total-raised: (+ (get total-raised talent-data) actual-cost),
        total-shares: (+ (get total-shares talent-data) shares-to-buy)
      })
    )
    
    (ok shares-to-buy)
  )
)

;; Deposit revenue for distribution
(define-public (deposit-revenue (talent-id uint) (amount uint))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (caller tx-sender)
      (platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
      (distributable-amount (- amount platform-fee))
      (current-nonce (unwrap! (get-total-distributions talent-id) err-not-found))
      (new-nonce (+ current-nonce u1))
    )
    (asserts! (is-eq caller (get owner talent-data)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> (get total-shares talent-data) u0) err-no-shares)
    
    ;; Transfer revenue from talent to contract
    (try! (stx-transfer? amount caller (as-contract tx-sender)))
    
    ;; Record distribution
    (map-set revenue-distributions
      { talent-id: talent-id, distribution-id: new-nonce }
      {
        amount: distributable-amount,
        timestamp: stacks-block-height,
        total-shares-at-distribution: (get total-shares talent-data)
      }
    )
    
    (map-set distribution-nonce
      { talent-id: talent-id }
      { nonce: new-nonce }
    )
    
    ;; Update talent data
    (map-set talents
      { talent-id: talent-id }
      (merge talent-data {
        total-revenue-deposited: (+ (get total-revenue-deposited talent-data) amount)
      })
    )
    
    ;; Track platform revenue
    (var-set total-platform-revenue (+ (var-get total-platform-revenue) platform-fee))
    
    (ok new-nonce)
  )
)

;; Claim earnings for a sponsor
(define-public (claim-earnings (talent-id uint))
  (let
    (
      (caller tx-sender)
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (sponsorship-data (unwrap! (get-sponsorship-info caller talent-id) err-not-found))
      (claimable (get unclaimed-earnings sponsorship-data))
    )
    (asserts! (> claimable u0) err-invalid-amount)
    
    ;; Transfer earnings to sponsor
    (try! (as-contract (stx-transfer? claimable tx-sender caller)))
    
    ;; Update sponsorship record
    (map-set sponsorships
      { sponsor: caller, talent-id: talent-id }
      (merge sponsorship-data {
        total-claimed: (+ (get total-claimed sponsorship-data) claimable),
        unclaimed-earnings: u0,
        last-claim-at: stacks-block-height
      })
    )
    
    (ok claimable)
  )
)

;; Process distribution for a specific sponsor (called after deposit-revenue)
(define-public (process-sponsor-distribution (talent-id uint) (distribution-id uint) (sponsor principal))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (distribution-data (unwrap! (get-distribution-info talent-id distribution-id) err-not-found))
      (sponsorship-data (unwrap! (get-sponsorship-info sponsor talent-id) err-not-found))
      (total-shares (get total-shares-at-distribution distribution-data))
      (sponsor-shares (get shares-owned sponsorship-data))
      (distribution-amount (get amount distribution-data))
      (sponsor-earnings (/ (* distribution-amount sponsor-shares) total-shares))
    )
    (asserts! (> sponsor-shares u0) err-no-shares)
    (asserts! (> total-shares u0) err-calculation-error)
    
    ;; Update unclaimed earnings
    (map-set sponsorships
      { sponsor: sponsor, talent-id: talent-id }
      (merge sponsorship-data {
        unclaimed-earnings: (+ (get unclaimed-earnings sponsorship-data) sponsor-earnings)
      })
    )
    
    (ok sponsor-earnings)
  )
)

;; Update talent information
(define-public (update-talent-info (talent-id uint) (name (string-ascii 50)) (category (string-ascii 30)))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get owner talent-data)) err-unauthorized)
    
    (map-set talents
      { talent-id: talent-id }
      (merge talent-data {
        name: name,
        category: category
      })
    )
    
    (ok true)
  )
)

;; Toggle funding status
(define-public (toggle-funding (talent-id uint))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get owner talent-data)) err-unauthorized)
    
    (map-set talents
      { talent-id: talent-id }
      (merge talent-data {
        funding-active: (not (get funding-active talent-data))
      })
    )
    
    (ok (not (get funding-active talent-data)))
  )
)

;; Admin functions

(define-public (verify-talent (talent-id uint))
  (let
    (
      (talent-data (unwrap! (get-talent-info talent-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set talents
      { talent-id: talent-id }
      (merge talent-data { verified: true })
    )
    
    (ok true)
  )
)

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-percentage) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

(define-public (set-min-sponsorship (new-min uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-min u0) err-invalid-amount)
    (var-set min-sponsorship-amount new-min)
    (ok true)
  )
)

(define-public (toggle-platform-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set platform-paused (not (var-get platform-paused)))
    (ok (var-get platform-paused))
  )
)

(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get total-platform-revenue)) err-insufficient-balance)
    
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set total-platform-revenue (- (var-get total-platform-revenue) amount))
    
    (ok amount)
  )
)

;; title: talent-sponsorship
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

