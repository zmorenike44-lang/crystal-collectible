;; Crystal Collectible - Dynamic NFT Trading Card Game
;; A blockchain gaming platform with evolving NFT cards and dual-token economy

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-card-not-found (err u103))
(define-constant err-invalid-card (err u104))
(define-constant err-battle-cooldown (err u105))
(define-constant err-already-staked (err u106))
(define-constant err-not-staked (err u107))
(define-constant err-insufficient-evolution-points (err u108))

;; Data Variables
(define-data-var last-card-id uint u0)
(define-data-var crystal-token-supply uint u0)
(define-data-var essence-token-supply uint u0)
(define-data-var battle-cooldown-blocks uint u144) ;; ~24 hours at 10min blocks
(define-data-var evolution-threshold uint u100)

;; Card Rarity Levels
(define-constant RARITY-COMMON u1)
(define-constant RARITY-RARE u2)
(define-constant RARITY-EPIC u3)
(define-constant RARITY-LEGENDARY u4)

;; Data Maps

;; NFT Card ownership and metadata
(define-map cards
  { card-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    rarity: uint,
    power: uint,
    defense: uint,
    evolution-level: uint,
    evolution-points: uint,
    last-battle-block: uint,
    total-battles: uint,
    total-wins: uint,
    is-staked: bool
  }
)

;; CRYSTAL token balances (gameplay rewards)
(define-map crystal-balances principal uint)

;; ESSENCE token balances (evolution & tournament rewards)
(define-map essence-balances principal uint)

;; User card collections
(define-map user-card-count principal uint)

;; Card rental system
(define-map card-rentals
  { card-id: uint }
  {
    renter: principal,
    rental-end-block: uint,
    rental-fee: uint
  }
)

;; Staking for passive rewards
(define-map staked-cards
  { card-id: uint }
  {
    stake-start-block: uint,
    accumulated-rewards: uint
  }
)

;; Tournament participation tracking
(define-map tournament-scores
  { tournament-id: uint, player: principal }
  { score: uint, rank: uint }
)

;; Council of Collectors voting power
(define-map collector-voting-power principal uint)

;; Read-only functions

(define-read-only (get-card-details (card-id uint))
  (map-get? cards { card-id: card-id })
)

(define-read-only (get-crystal-balance (account principal))
  (default-to u0 (map-get? crystal-balances account))
)

(define-read-only (get-essence-balance (account principal))
  (default-to u0 (map-get? essence-balances account))
)

(define-read-only (get-user-card-count (user principal))
  (default-to u0 (map-get? user-card-count user))
)

(define-read-only (get-voting-power (collector principal))
  (default-to u0 (map-get? collector-voting-power collector))
)

(define-read-only (get-card-rental (card-id uint))
  (map-get? card-rentals { card-id: card-id })
)

(define-read-only (get-total-crystal-supply)
  (var-get crystal-token-supply)
)

(define-read-only (get-total-essence-supply)
  (var-get essence-token-supply)
)

(define-read-only (is-card-available-for-battle (card-id uint))
  (match (map-get? cards { card-id: card-id })
    card-data 
      (let ((blocks-since-battle (- block-height (get last-battle-block card-data))))
        (>= blocks-since-battle (var-get battle-cooldown-blocks)))
    false
  )
)

;; Private functions

(define-private (mint-crystal-tokens (recipient principal) (amount uint))
  (begin
    (map-set crystal-balances recipient 
      (+ (get-crystal-balance recipient) amount))
    (var-set crystal-token-supply (+ (var-get crystal-token-supply) amount))
    (ok true)
  )
)

(define-private (mint-essence-tokens (recipient principal) (amount uint))
  (begin
    (map-set essence-balances recipient 
      (+ (get-essence-balance recipient) amount))
    (var-set essence-token-supply (+ (var-get essence-token-supply) amount))
    (ok true)
  )
)

(define-private (calculate-battle-rewards (winner-power uint) (loser-power uint))
  (let ((power-diff (if (> winner-power loser-power) 
                       (- winner-power loser-power) 
                       u1)))
    (+ u10 (/ power-diff u10))) ;; Base 10 CRYSTAL + bonus based on power difference
)

(define-private (calculate-evolution-bonus (evolution-level uint))
  (* evolution-level u5) ;; 5 bonus points per evolution level
)

(define-private (update-voting-power (collector principal))
  (let (
    (card-count (get-user-card-count collector))
    (crystal-balance (get-crystal-balance collector))
    (essence-balance (get-essence-balance collector))
  )
    (map-set collector-voting-power collector
      (+ card-count (/ crystal-balance u100) (/ essence-balance u50)))
    (ok true)
  )
)

;; Public functions

;; Mint a new NFT card
(define-public (mint-card (name (string-ascii 50)) (rarity uint) (power uint) (defense uint))
  (let (
    (new-card-id (+ (var-get last-card-id) u1))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= rarity RARITY-COMMON) (<= rarity RARITY-LEGENDARY)) err-invalid-card)
    
    (map-set cards { card-id: new-card-id }
      {
        owner: tx-sender,
        name: name,
        rarity: rarity,
        power: power,
        defense: defense,
        evolution-level: u0,
        evolution-points: u0,
        last-battle-block: u0,
        total-battles: u0,
        total-wins: u0,
        is-staked: false
      }
    )
    
    (map-set user-card-count tx-sender 
      (+ (get-user-card-count tx-sender) u1))
    
    (var-set last-card-id new-card-id)
    (ok new-card-id)
  )
)

;; Transfer card ownership
(define-public (transfer-card (card-id uint) (recipient principal))
  (let (
    (card-data (unwrap! (map-get? cards { card-id: card-id }) err-card-not-found))
  )
    (asserts! (is-eq tx-sender (get owner card-data)) err-not-token-owner)
    (asserts! (not (get is-staked card-data)) err-already-staked)
    
    ;; Update card owner
    (map-set cards { card-id: card-id }
      (merge card-data { owner: recipient })
    )
    
    ;; Update card counts
    (map-set user-card-count tx-sender 
      (- (get-user-card-count tx-sender) u1))
    (map-set user-card-count recipient 
      (+ (get-user-card-count recipient) u1))
    
    ;; Update voting power for both parties
    (unwrap! (update-voting-power tx-sender) err-owner-only)
    (unwrap! (update-voting-power recipient) err-owner-only)
    
    (ok true)
  )
)

;; Battle system - simplified version
(define-public (initiate-battle (attacker-card-id uint) (defender-card-id uint))
  (let (
    (attacker-card (unwrap! (map-get? cards { card-id: attacker-card-id }) err-card-not-found))
    (defender-card (unwrap! (map-get? cards { card-id: defender-card-id }) err-card-not-found))
    (attacker-total-power (+ (get power attacker-card) (calculate-evolution-bonus (get evolution-level attacker-card))))
    (defender-total-power (+ (get power defender-card) (get defense defender-card)))
  )
    ;; Verify ownership and battle availability
    (asserts! (is-eq tx-sender (get owner attacker-card)) err-not-token-owner)
    (asserts! (is-card-available-for-battle attacker-card-id) err-battle-cooldown)
    
    ;; Determine winner (simple power comparison)
    (let (
      (attacker-wins (> attacker-total-power defender-total-power))
      (reward-amount (calculate-battle-rewards attacker-total-power defender-total-power))
    )
      ;; Update attacker card stats
      (map-set cards { card-id: attacker-card-id }
        (merge attacker-card {
          last-battle-block: block-height,
          total-battles: (+ (get total-battles attacker-card) u1),
          total-wins: (if attacker-wins 
                         (+ (get total-wins attacker-card) u1) 
                         (get total-wins attacker-card)),
          evolution-points: (+ (get evolution-points attacker-card) u10)
        })
      )
      
      ;; Update defender card stats
      (map-set cards { card-id: defender-card-id }
        (merge defender-card {
          total-battles: (+ (get total-battles defender-card) u1),
          total-wins: (if (not attacker-wins) 
                         (+ (get total-wins defender-card) u1) 
                         (get total-wins defender-card))
        })
      )
      
      ;; Reward winner with CRYSTAL tokens
      (if attacker-wins
        (unwrap! (mint-crystal-tokens tx-sender reward-amount) err-insufficient-balance)
        (unwrap! (mint-crystal-tokens (get owner defender-card) reward-amount) err-insufficient-balance)
      )
      
      (ok attacker-wins)
    )
  )
)

;; Evolve card when threshold is reached
(define-public (evolve-card (card-id uint))
  (let (
    (card-data (unwrap! (map-get? cards { card-id: card-id }) err-card-not-found))
  )
    (asserts! (is-eq tx-sender (get owner card-data)) err-not-token-owner)
    (asserts! (>= (get evolution-points card-data) (var-get evolution-threshold)) 
              err-insufficient-evolution-points)
    
    ;; Evolve the card
    (map-set cards { card-id: card-id }
      (merge card-data {
        evolution-level: (+ (get evolution-level card-data) u1),
        evolution-points: u0,
        power: (+ (get power card-data) u10),
        defense: (+ (get defense card-data) u5)
      })
    )
    
    ;; Reward ESSENCE tokens for evolution
    (unwrap! (mint-essence-tokens tx-sender u50) err-insufficient-balance)
    
    (ok true)
  )
)

;; Stake card for passive rewards
(define-public (stake-card (card-id uint))
  (let (
    (card-data (unwrap! (map-get? cards { card-id: card-id }) err-card-not-found))
  )
    (asserts! (is-eq tx-sender (get owner card-data)) err-not-token-owner)
    (asserts! (not (get is-staked card-data)) err-already-staked)
    
    ;; Mark card as staked
    (map-set cards { card-id: card-id }
      (merge card-data { is-staked: true })
    )
    
    ;; Record staking details
    (map-set staked-cards { card-id: card-id }
      {
        stake-start-block: block-height,
        accumulated-rewards: u0
      }
    )
    
    (ok true)
  )
)

;; Unstake card and claim rewards
(define-public (unstake-card (card-id uint))
  (let (
    (card-data (unwrap! (map-get? cards { card-id: card-id }) err-card-not-found))
    (stake-data (unwrap! (map-get? staked-cards { card-id: card-id }) err-not-staked))
    (blocks-staked (- block-height (get stake-start-block stake-data)))
    (staking-rewards (/ blocks-staked u10)) ;; 1 CRYSTAL per 10 blocks
  )
    (asserts! (is-eq tx-sender (get owner card-data)) err-not-token-owner)
    (asserts! (get is-staked card-data) err-not-staked)
    
    ;; Unstake card
    (map-set cards { card-id: card-id }
      (merge card-data { is-staked: false })
    )
    
    ;; Remove staking record
    (map-delete staked-cards { card-id: card-id })
    
    ;; Distribute rewards
    (unwrap! (mint-crystal-tokens tx-sender staking-rewards) err-insufficient-balance)
    
    (ok staking-rewards)
  )
)

;; Rent out a card
(define-public (rent-card (card-id uint) (rental-blocks uint) (rental-fee uint))
  (let (
    (card-data (unwrap! (map-get? cards { card-id: card-id }) err-card-not-found))
  )
    (asserts! (is-eq tx-sender (get owner card-data)) err-not-token-owner)
    (asserts! (not (get is-staked card-data)) err-already-staked)
    
    (map-set card-rentals { card-id: card-id }
      {
        renter: tx-sender,
        rental-end-block: (+ block-height rental-blocks),
        rental-fee: rental-fee
      }
    )
    
    (ok true)
  )
)

;; Transfer CRYSTAL tokens
(define-public (transfer-crystal (amount uint) (recipient principal))
  (let (
    (sender-balance (get-crystal-balance tx-sender))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set crystal-balances tx-sender (- sender-balance amount))
    (map-set crystal-balances recipient (+ (get-crystal-balance recipient) amount))
    
    (ok true)
  )
)

;; Transfer ESSENCE tokens
(define-public (transfer-essence (amount uint) (recipient principal))
  (let (
    (sender-balance (get-essence-balance tx-sender))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set essence-balances tx-sender (- sender-balance amount))
    (map-set essence-balances recipient (+ (get-essence-balance recipient) amount))
    
    (ok true)
  )
)

;; Admin function to update battle cooldown
(define-public (set-battle-cooldown (new-cooldown uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set battle-cooldown-blocks new-cooldown)
    (ok true)
  )
)

;; Admin function to update evolution threshold
(define-public (set-evolution-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set evolution-threshold new-threshold)
    (ok true)
  )
)

;; Initialize contract
(begin
  (var-set last-card-id u0)
  (var-set crystal-token-supply u0)
  (var-set essence-token-supply u0)
)
