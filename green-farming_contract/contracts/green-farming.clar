;; title: green-farming
;; version: 1.0.0
;; summary: Liquidity mining rewards for carbon credit market makers
;; description: This contract allows market makers to stake liquidity and earn rewards
;;              proportional to their contribution to the carbon credit marketplace.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-already-staked (err u103))
(define-constant err-no-stake (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-reward-pool-empty (err u106))
(define-constant err-too-early (err u107))

;; Minimum stake period in blocks (approximately 1 day at 10 min/block)
(define-constant min-stake-period u144)

;; data vars
;;
(define-data-var reward-rate uint u100) ;; Rewards per 1000 units staked per block
(define-data-var total-staked uint u0)
(define-data-var reward-pool uint u0)
(define-data-var contract-paused bool false)

;; data maps
;;
;; Track individual stakes
(define-map stakes
  principal
  {
    amount: uint,
    start-block: uint,
    last-claim-block: uint,
    carbon-credits: uint
  }
)

;; Track market maker statistics
(define-map market-maker-stats
  principal
  {
    total-rewards-claimed: uint,
    total-carbon-credits: uint,
    stake-count: uint
  }
)

;; Track reward multipliers for high-performing market makers
(define-map reward-multipliers
  principal
  uint ;; Multiplier in basis points (10000 = 1x, 15000 = 1.5x)
)

;; public functions
;;

;; Stake liquidity to earn rewards
(define-public (stake-liquidity (amount uint))
  (let
    (
      (staker tx-sender)
      (existing-stake (map-get? stakes staker))
    )
    ;; Validations
    (asserts! (not (var-get contract-paused)) (err u108))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-none existing-stake) err-already-staked)

    ;; Record the stake
    (map-set stakes staker {
      amount: amount,
      start-block: block-height,
      last-claim-block: block-height,
      carbon-credits: u0
    })

    ;; Update total staked
    (var-set total-staked (+ (var-get total-staked) amount))

    ;; Update stats
    (update-market-maker-stats staker u0 u0)

    (ok true)
  )
)

;; Add carbon credits earned from market making activities
(define-public (add-carbon-credits (amount uint))
  (let
    (
      (staker tx-sender)
      (stake-data (unwrap! (map-get? stakes staker) err-no-stake))
    )
    ;; Update stake with new carbon credits
    (map-set stakes staker
      (merge stake-data { carbon-credits: (+ (get carbon-credits stake-data) amount) })
    )

    ;; Update stats
    (update-market-maker-stats-carbon staker amount)

    (ok true)
  )
)

;; Claim accumulated rewards
(define-public (claim-rewards)
  (let
    (
      (claimer tx-sender)
      (stake-data (unwrap! (map-get? stakes claimer) err-no-stake))
      (rewards (calculate-rewards claimer))
    )
    ;; Validations
    (asserts! (not (var-get contract-paused)) (err u108))
    (asserts! (> rewards u0) err-invalid-amount)
    (asserts! (>= (var-get reward-pool) rewards) err-reward-pool-empty)

    ;; Update last claim block
    (map-set stakes claimer
      (merge stake-data { last-claim-block: block-height })
    )

    ;; Update reward pool
    (var-set reward-pool (- (var-get reward-pool) rewards))

    ;; Update stats
    (update-market-maker-stats claimer rewards u0)

    (ok rewards)
  )
)

;; Unstake liquidity and claim remaining rewards
(define-public (unstake-liquidity)
  (let
    (
      (staker tx-sender)
      (stake-data (unwrap! (map-get? stakes staker) err-no-stake))
      (staked-amount (get amount stake-data))
      (rewards (calculate-rewards staker))
    )
    ;; Validations
    (asserts! (not (var-get contract-paused)) (err u108))
    (asserts! (>= (- block-height (get start-block stake-data)) min-stake-period) err-too-early)

    ;; Claim any remaining rewards if available
    (if (and (> rewards u0) (>= (var-get reward-pool) rewards))
      (begin
        (var-set reward-pool (- (var-get reward-pool) rewards))
        (update-market-maker-stats staker rewards u0)
      )
      false
    )

    ;; Remove stake
    (map-delete stakes staker)

    ;; Update total staked
    (var-set total-staked (- (var-get total-staked) staked-amount))

    (ok { amount: staked-amount, rewards: rewards })
  )
)

;; Admin: Fund the reward pool
(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)

    (var-set reward-pool (+ (var-get reward-pool) amount))
    (ok true)
  )
)

;; Admin: Update reward rate
(define-public (set-reward-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)

    (var-set reward-rate new-rate)
    (ok true)
  )
)

;; Admin: Set reward multiplier for a market maker
(define-public (set-reward-multiplier (market-maker principal) (multiplier uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= multiplier u10000) (<= multiplier u30000)) err-invalid-amount)

    (map-set reward-multipliers market-maker multiplier)
    (ok true)
  )
)

;; Admin: Pause/unpause contract
(define-public (set-contract-paused (paused bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)

    (var-set contract-paused paused)
    (ok true)
  )
)

;; read only functions
;;

;; Calculate pending rewards for a staker
(define-read-only (calculate-rewards (staker principal))
  (match (map-get? stakes staker)
    stake-data
      (let
        (
          (amount (get amount stake-data))
          (blocks-since-claim (- block-height (get last-claim-block stake-data)))
          (base-rewards (/ (* (* amount (var-get reward-rate)) blocks-since-claim) u1000))
          (multiplier (default-to u10000 (map-get? reward-multipliers staker)))
          (final-rewards (/ (* base-rewards multiplier) u10000))
        )
        final-rewards
      )
    u0
  )
)

;; Get stake information for a user
(define-read-only (get-stake-info (user principal))
  (map-get? stakes user)
)

;; Get market maker statistics
(define-read-only (get-market-maker-stats (user principal))
  (map-get? market-maker-stats user)
)

;; Get reward multiplier for a user
(define-read-only (get-reward-multiplier (user principal))
  (default-to u10000 (map-get? reward-multipliers user))
)

;; Get total staked amount
(define-read-only (get-total-staked)
  (ok (var-get total-staked))
)

;; Get current reward rate
(define-read-only (get-reward-rate)
  (ok (var-get reward-rate))
)

;; Get reward pool balance
(define-read-only (get-reward-pool)
  (ok (var-get reward-pool))
)

;; Check if contract is paused
(define-read-only (is-paused)
  (ok (var-get contract-paused))
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (ok contract-owner)
)

;; private functions
;;

;; Update market maker statistics
(define-private (update-market-maker-stats (user principal) (rewards uint) (increment-count uint))
  (let
    (
      (current-stats (default-to
        { total-rewards-claimed: u0, total-carbon-credits: u0, stake-count: u0 }
        (map-get? market-maker-stats user)
      ))
    )
    (begin
      (map-set market-maker-stats user {
        total-rewards-claimed: (+ (get total-rewards-claimed current-stats) rewards),
        total-carbon-credits: (get total-carbon-credits current-stats),
        stake-count: (+ (get stake-count current-stats) u1)
      })
      true
    )
  )
)

;; Update market maker carbon credit statistics
(define-private (update-market-maker-stats-carbon (user principal) (carbon-credits uint))
  (let
    (
      (current-stats (default-to
        { total-rewards-claimed: u0, total-carbon-credits: u0, stake-count: u0 }
        (map-get? market-maker-stats user)
      ))
    )
    (map-set market-maker-stats user
      (merge current-stats { total-carbon-credits: (+ (get total-carbon-credits current-stats) carbon-credits) })
    )
  )
)
