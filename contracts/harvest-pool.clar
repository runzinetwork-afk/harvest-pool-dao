;; Harvest Pool DAO - Cooperative Harvest Contribution and Profit Sharing System
;; A blockchain-backed system for agricultural cooperatives to pool harvest contributions
;; and distribute profits based on verified member contributions.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-CONTRIBUTION-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-VERIFIED (err u105))
(define-constant ERR-NOT-VALIDATOR (err u106))
(define-constant ERR-INSUFFICIENT-BALANCE (err u107))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u108))
(define-constant ERR-ALREADY-VOTED (err u109))
(define-constant ERR-PROPOSAL-EXPIRED (err u110))
(define-constant ERR-INVALID-QUALITY (err u111))
(define-constant ERR-NO-CONTRIBUTIONS (err u112))

(define-constant QUALITY-PREMIUM u150)
(define-constant QUALITY-STANDARD u100)
(define-constant QUALITY-BASIC u75)
(define-constant PROPOSAL-DURATION u144) ;; roughly 1 day in blocks

;; Data Variables
(define-data-var total-members uint u0)
(define-data-var total-verified-contributions uint u0)
(define-data-var total-profit-pool uint u0)
(define-data-var contribution-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var quality-multiplier-premium uint QUALITY-PREMIUM)
(define-data-var quality-multiplier-standard uint QUALITY-STANDARD)
(define-data-var quality-multiplier-basic uint QUALITY-BASIC)

;; Data Maps
(define-map members
  principal
  {
    joined-at: uint,
    total-contributions: uint,
    verified-contributions: uint,
    claimed-amount: uint,
    is-active: bool
  }
)

(define-map validators principal bool)

(define-map contributions
  uint
  {
    contributor: principal,
    amount: uint,
    quality-grade: (string-ascii 10),
    submitted-at: uint,
    verified: bool,
    verified-by: (optional principal),
    verified-at: (optional uint),
    weighted-amount: uint
  }
)

(define-map contribution-indices
  { contributor: principal, index: uint }
  uint
)

(define-map member-contribution-count principal uint)

(define-map proposals
  uint
  {
    proposer: principal,
    description: (string-utf8 256),
    created-at: uint,
    expires-at: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool,
    proposal-type: (string-ascii 20)
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  bool
)

;; Private Functions
(define-private (calculate-weighted-amount (amount uint) (quality-grade (string-ascii 10)))
  (let
    (
      (multiplier
        (if (is-eq quality-grade "premium")
          (var-get quality-multiplier-premium)
          (if (is-eq quality-grade "standard")
            (var-get quality-multiplier-standard)
            (var-get quality-multiplier-basic)
          )
        )
      )
    )
    (/ (* amount multiplier) u100)
  )
)

(define-private (is-valid-quality-grade (grade (string-ascii 10)))
  (or
    (is-eq grade "premium")
    (or (is-eq grade "standard") (is-eq grade "basic"))
  )
)

;; Read-Only Functions
(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

(define-read-only (get-contribution-info (contribution-id uint))
  (map-get? contributions contribution-id)
)

(define-read-only (is-validator (address principal))
  (default-to false (map-get? validators address))
)

(define-read-only (get-total-members)
  (var-get total-members)
)

(define-read-only (get-total-verified-contributions)
  (var-get total-verified-contributions)
)

(define-read-only (get-total-profit-pool)
  (var-get total-profit-pool)
)

(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (calculate-member-share (member principal))
  (let
    (
      (member-data (unwrap! (map-get? members member) (err ERR-NOT-MEMBER)))
      (member-contributions (get verified-contributions member-data))
      (total-contributions (var-get total-verified-contributions))
    )
    (if (> total-contributions u0)
      (ok (/ (* (var-get total-profit-pool) member-contributions) total-contributions))
      (ok u0)
    )
  )
)

(define-read-only (get-member-contribution-count (member principal))
  (default-to u0 (map-get? member-contribution-count member))
)

(define-read-only (get-member-contribution-by-index (member principal) (index uint))
  (match (map-get? contribution-indices { contributor: member, index: index })
    contribution-id (map-get? contributions contribution-id)
    none
  )
)

(define-read-only (get-quality-multipliers)
  {
    premium: (var-get quality-multiplier-premium),
    standard: (var-get quality-multiplier-standard),
    basic: (var-get quality-multiplier-basic)
  }
)

;; Public Functions

;; Member Management
(define-public (register-member)
  (let
    (
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? members caller)) ERR-ALREADY-MEMBER)
    (map-set members caller {
      joined-at: stacks-block-height,
      total-contributions: u0,
      verified-contributions: u0,
      claimed-amount: u0,
      is-active: true
    })
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (deactivate-membership)
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) ERR-NOT-MEMBER))
    )
    (map-set members caller (merge member-data { is-active: false }))
    (ok true)
  )
)

;; Contribution Management
(define-public (submit-contribution (amount uint) (quality-grade (string-ascii 10)))
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) ERR-NOT-MEMBER))
      (contribution-id (+ (var-get contribution-counter) u1))
      (member-count (get-member-contribution-count caller))
    )
    (asserts! (get is-active member-data) ERR-NOT-MEMBER)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-valid-quality-grade quality-grade) ERR-INVALID-QUALITY)
    
    (map-set contributions contribution-id {
      contributor: caller,
      amount: amount,
      quality-grade: quality-grade,
      submitted-at: stacks-block-height,
      verified: false,
      verified-by: none,
      verified-at: none,
      weighted-amount: u0
    })
    
    (map-set contribution-indices 
      { contributor: caller, index: member-count }
      contribution-id
    )
    
    (map-set member-contribution-count caller (+ member-count u1))
    
    (map-set members caller (merge member-data {
      total-contributions: (+ (get total-contributions member-data) amount)
    }))
    
    (var-set contribution-counter contribution-id)
    (ok contribution-id)
  )
)

(define-public (verify-contribution (contribution-id uint))
  (let
    (
      (caller tx-sender)
      (contribution-data (unwrap! (map-get? contributions contribution-id) ERR-CONTRIBUTION-NOT-FOUND))
      (contributor (get contributor contribution-data))
      (member-data (unwrap! (map-get? members contributor) ERR-NOT-MEMBER))
      (weighted-amt (calculate-weighted-amount (get amount contribution-data) (get quality-grade contribution-data)))
    )
    (asserts! (is-validator caller) ERR-NOT-VALIDATOR)
    (asserts! (not (get verified contribution-data)) ERR-ALREADY-VERIFIED)
    
    (map-set contributions contribution-id (merge contribution-data {
      verified: true,
      verified-by: (some caller),
      verified-at: (some stacks-block-height),
      weighted-amount: weighted-amt
    }))
    
    (map-set members contributor (merge member-data {
      verified-contributions: (+ (get verified-contributions member-data) weighted-amt)
    }))
    
    (var-set total-verified-contributions (+ (var-get total-verified-contributions) weighted-amt))
    (ok true)
  )
)

;; Profit Distribution
(define-public (add-profit-to-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (var-set total-profit-pool (+ (var-get total-profit-pool) amount))
    (ok true)
  )
)

(define-public (claim-profit)
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) ERR-NOT-MEMBER))
      (share-amount (unwrap! (calculate-member-share caller) ERR-NO-CONTRIBUTIONS))
      (already-claimed (get claimed-amount member-data))
      (claimable (if (>= share-amount already-claimed) (- share-amount already-claimed) u0))
    )
    (asserts! (get is-active member-data) ERR-NOT-MEMBER)
    (asserts! (> claimable u0) ERR-INSUFFICIENT-BALANCE)
    (asserts! (>= (var-get total-profit-pool) claimable) ERR-INSUFFICIENT-BALANCE)
    
    (map-set members caller (merge member-data {
      claimed-amount: (+ already-claimed claimable)
    }))
    
    (var-set total-profit-pool (- (var-get total-profit-pool) claimable))
    (ok claimable)
  )
)

;; Governance
(define-public (create-proposal (description (string-utf8 256)) (proposal-type (string-ascii 20)))
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) ERR-NOT-MEMBER))
      (proposal-id (+ (var-get proposal-counter) u1))
    )
    (asserts! (get is-active member-data) ERR-NOT-MEMBER)
    
    (map-set proposals proposal-id {
      proposer: caller,
      description: description,
      created-at: stacks-block-height,
      expires-at: (+ stacks-block-height PROPOSAL-DURATION),
      yes-votes: u0,
      no-votes: u0,
      executed: false,
      proposal-type: proposal-type
    })
    
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) ERR-NOT-MEMBER))
      (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (voting-power (get verified-contributions member-data))
    )
    (asserts! (get is-active member-data) ERR-NOT-MEMBER)
    (asserts! (not (has-voted proposal-id caller)) ERR-ALREADY-VOTED)
    (asserts! (<= stacks-block-height (get expires-at proposal-data)) ERR-PROPOSAL-EXPIRED)
    
    (map-set proposal-votes { proposal-id: proposal-id, voter: caller } true)
    
    (map-set proposals proposal-id (merge proposal-data {
      yes-votes: (if vote-yes (+ (get yes-votes proposal-data) voting-power) (get yes-votes proposal-data)),
      no-votes: (if vote-yes (get no-votes proposal-data) (+ (get no-votes proposal-data) voting-power))
    }))
    
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (get executed proposal-data)) ERR-ALREADY-VERIFIED)
    (asserts! (> (get yes-votes proposal-data) (get no-votes proposal-data)) ERR-NOT-AUTHORIZED)
    
    (map-set proposals proposal-id (merge proposal-data { executed: true }))
    (ok true)
  )
)

;; Administrative Functions
(define-public (authorize-validator (validator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set validators validator true)
    (ok true)
  )
)

(define-public (revoke-validator (validator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set validators validator false)
    (ok true)
  )
)

(define-public (update-quality-multipliers (premium uint) (standard uint) (basic uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (> premium u0) (> standard u0) (> basic u0)) ERR-INVALID-AMOUNT)
    (var-set quality-multiplier-premium premium)
    (var-set quality-multiplier-standard standard)
    (var-set quality-multiplier-basic basic)
    (ok true)
  )
)

;; title: harvest-pool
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

