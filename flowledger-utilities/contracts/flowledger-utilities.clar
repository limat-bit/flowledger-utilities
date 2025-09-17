;; FlowLedger - Decentralized Renewable Energy Protocol
;; Simple implementation for energy tokenization and trading

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_POOL_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_CAPACITY (err u105))

;; Data Variables
(define-data-var total-flow-shares uint u0)
(define-data-var next-pool-id uint u1)
(define-data-var next-vault-id uint u1)

;; Data Maps
;; FlowShares token balances
(define-map flow-shares-balances principal uint)

;; Energy Supply Pools
(define-map energy-pools 
  uint 
  {
    owner: principal,
    capacity: uint,
    staked-amount: uint,
    energy-type: (string-ascii 32),
    active: bool
  }
)

;; Utility Vaults
(define-map utility-vaults
  uint
  {
    owner: principal,
    total-capacity: uint,
    pooled-resources: (list 10 uint),
    locked-until: uint
  }
)

;; User stakes in pools
(define-map user-stakes
  { user: principal, pool-id: uint }
  { amount: uint, timestamp: uint }
)

;; Pool ownership tracking
(define-map pool-owners principal (list 10 uint))

;; Read-only functions
(define-read-only (get-flow-shares-balance (user principal))
  (default-to u0 (map-get? flow-shares-balances user))
)

(define-read-only (get-total-flow-shares)
  (var-get total-flow-shares)
)

(define-read-only (get-energy-pool (pool-id uint))
  (map-get? energy-pools pool-id)
)

(define-read-only (get-utility-vault (vault-id uint))
  (map-get? utility-vaults vault-id)
)

(define-read-only (get-user-stake (user principal) (pool-id uint))
  (map-get? user-stakes { user: user, pool-id: pool-id })
)

(define-read-only (get-next-pool-id)
  (var-get next-pool-id)
)

(define-read-only (get-next-vault-id)
  (var-get next-vault-id)
)

;; Private functions
(define-private (mint-flow-shares (recipient principal) (amount uint))
  (let
    (
      (current-balance (get-flow-shares-balance recipient))
      (new-balance (+ current-balance amount))
      (new-total (+ (var-get total-flow-shares) amount))
    )
    (begin
      (map-set flow-shares-balances recipient new-balance)
      (var-set total-flow-shares new-total)
      true
    )
  )
)

(define-private (burn-flow-shares (holder principal) (amount uint))
  (let
    (
      (current-balance (get-flow-shares-balance holder))
      (new-total (- (var-get total-flow-shares) amount))
    )
    (if (>= current-balance amount)
      (begin
        (map-set flow-shares-balances holder (- current-balance amount))
        (var-set total-flow-shares new-total)
        (ok true)
      )
      ERR_INSUFFICIENT_BALANCE
    )
  )
)

;; Public functions

;; Create a new Energy Supply Pool
(define-public (create-energy-pool (capacity uint) (energy-type (string-ascii 32)))
  (let
    (
      (pool-id (var-get next-pool-id))
    )
    (if (> capacity u0)
      (begin
        (map-set energy-pools pool-id
          {
            owner: tx-sender,
            capacity: capacity,
            staked-amount: u0,
            energy-type: energy-type,
            active: true
          }
        )
        (var-set next-pool-id (+ pool-id u1))
        ;; Mint initial FlowShares based on capacity
        (mint-flow-shares tx-sender (/ capacity u10))
        (ok pool-id)
      )
      ERR_INVALID_CAPACITY
    )
  )
)

;; Stake capacity in an Energy Supply Pool
(define-public (stake-in-pool (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (map-get? energy-pools pool-id) ERR_POOL_NOT_FOUND))
      (current-stake (default-to { amount: u0, timestamp: u0 } 
                      (map-get? user-stakes { user: tx-sender, pool-id: pool-id })))
    )
    (if (and (> amount u0) (get active pool))
      (begin
        ;; Update user stake
        (map-set user-stakes 
          { user: tx-sender, pool-id: pool-id }
          { amount: (+ (get amount current-stake) amount), timestamp: block-height }
        )
        ;; Update pool staked amount
        (map-set energy-pools pool-id
          (merge pool { staked-amount: (+ (get staked-amount pool) amount) })
        )
        ;; Mint FlowShares as rewards (simplified calculation)
        (mint-flow-shares tx-sender (/ amount u100))
        (ok true)
      )
      ERR_INVALID_AMOUNT
    )
  )
)

;; Create a Utility Vault by bundling multiple pools
(define-public (create-utility-vault (pool-ids (list 10 uint)) (lock-duration uint))
  (let
    (
      (vault-id (var-get next-vault-id))
      (total-capacity (fold calculate-total-capacity pool-ids u0))
    )
    (if (> total-capacity u0)
      (begin
        (map-set utility-vaults vault-id
          {
            owner: tx-sender,
            total-capacity: total-capacity,
            pooled-resources: pool-ids,
            locked-until: (+ block-height lock-duration)
          }
        )
        (var-set next-vault-id (+ vault-id u1))
        ;; Mint premium FlowShares for vault creation
        (mint-flow-shares tx-sender (/ total-capacity u5))
        (ok vault-id)
      )
      ERR_INVALID_CAPACITY
    )
  )
)

;; Helper function to calculate total capacity
(define-private (calculate-total-capacity (pool-id uint) (acc uint))
  (match (map-get? energy-pools pool-id)
    pool (+ acc (get capacity pool))
    acc
  )
)

;; Transfer FlowShares between users
(define-public (transfer-flow-shares (recipient principal) (amount uint))
  (let
    (
      (sender-balance (get-flow-shares-balance tx-sender))
      (recipient-balance (get-flow-shares-balance recipient))
    )
    (if (>= sender-balance amount)
      (begin
        (map-set flow-shares-balances tx-sender (- sender-balance amount))
        (map-set flow-shares-balances recipient (+ recipient-balance amount))
        (ok true)
      )
      ERR_INSUFFICIENT_BALANCE
    )
  )
)

;; Withdraw stake from pool (simplified)
(define-public (withdraw-from-pool (pool-id uint) (amount uint))
  (let
    (
      (user-stake (unwrap! (map-get? user-stakes { user: tx-sender, pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (pool (unwrap! (map-get? energy-pools pool-id) ERR_POOL_NOT_FOUND))
    )
    (if (>= (get amount user-stake) amount)
      (begin
        ;; Update user stake
        (map-set user-stakes 
          { user: tx-sender, pool-id: pool-id }
          (merge user-stake { amount: (- (get amount user-stake) amount) })
        )
        ;; Update pool staked amount
        (map-set energy-pools pool-id
          (merge pool { staked-amount: (- (get staked-amount pool) amount) })
        )
        ;; Burn some FlowShares (withdrawal fee)
        (try! (burn-flow-shares tx-sender (/ amount u200)))
        (ok true)
      )
      ERR_INSUFFICIENT_BALANCE
    )
  )
)

;; Emergency functions (contract owner only)
(define-public (emergency-pause-pool (pool-id uint))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (match (map-get? energy-pools pool-id)
      pool (begin
        (map-set energy-pools pool-id (merge pool { active: false }))
        (ok true)
      )
      ERR_POOL_NOT_FOUND
    )
    ERR_UNAUTHORIZED
  )
)

(define-public (emergency-activate-pool (pool-id uint))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (match (map-get? energy-pools pool-id)
      pool (begin
        (map-set energy-pools pool-id (merge pool { active: true }))
        (ok true)
      )
      ERR_POOL_NOT_FOUND
    )
    ERR_UNAUTHORIZED
  )
)