;; title: BtcHarvest
;; version: 1.0.0
;; summary: AMM Liquidity Pool for Bitcoin Yield Farming
;; description: A dedicated AMM liquidity pool for Bitcoin yield farming strategies,
;;              offering tokenized returns on staked BTC.

;; traits
;;

;; token definitions
;; LP token representing share in the liquidity pool
(define-fungible-token btc-harvest-lp)

;; Reward token for yield farming
(define-fungible-token harvest-reward)

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-BALANCE (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-POOL-EMPTY (err u103))
(define-constant ERR-SLIPPAGE-TOO-HIGH (err u104))
(define-constant ERR-ZERO-LIQUIDITY (err u105))
(define-constant ERR-ALREADY-INITIALIZED (err u106))
(define-constant ERR-NOT-INITIALIZED (err u107))
(define-constant ERR-TRANSFER-FAILED (err u108))
(define-constant ERR-NO-STAKE (err u109))

;; Basis points for fee calculation (0.3% = 30 basis points)
(define-constant SWAP-FEE u30)
(define-constant FEE-DENOMINATOR u10000)

;; Reward rate per block (in micro units)
(define-constant REWARD-RATE-PER-BLOCK u1000000)

;; data vars
(define-data-var pool-initialized bool false)
(define-data-var total-stx-reserve uint u0)
(define-data-var total-btc-reserve uint u0)
(define-data-var total-lp-supply uint u0)
(define-data-var last-reward-block uint u0)
(define-data-var accumulated-reward-per-share uint u0)
(define-data-var total-staked-lp uint u0)

;; data maps
;; Track individual liquidity provider positions
(define-map liquidity-providers
    principal
    {
        lp-tokens: uint,
        stx-deposited: uint,
        btc-deposited: uint
    }
)

;; Track staking positions for yield farming
(define-map staking-positions
    principal
    {
        staked-amount: uint,
        reward-debt: uint,
        pending-rewards: uint,
        last-stake-block: uint
    }
)

;; private functions (must be defined before public functions that use them)

;; Helper to get the original caller
(define-private (get-caller)
    tx-sender
)

;; Integer square root helper for fold iteration
(define-private (sqrti-inner (i uint) (state (tuple (n uint) (result uint))))
    (let (
        (n (get n state))
        (x (get result state))
        (x1 (/ (+ x (/ n x)) u2))
    )
        (if (>= x1 x)
            state
            (tuple (n n) (result x1))
        )
    )
)

;; Integer square root using Newton's method with fold
(define-private (sqrti (n uint))
    (if (<= n u1)
        n
        (let (
            (x0 (/ n u2))
            (iterations (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20))
            (final-state (fold sqrti-inner iterations (tuple (n n) (result x0))))
        )
            (get result final-state)
        )
    )
)

;; public functions

;; Initialize the pool with initial liquidity
(define-public (initialize-pool (stx-amount uint) (btc-amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (not (var-get pool-initialized)) ERR-ALREADY-INITIALIZED)
        (asserts! (> stx-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> btc-amount u0) ERR-INVALID-AMOUNT)

        ;; Transfer STX to contract
        (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))

        ;; Calculate initial LP tokens (geometric mean)
        (let (
            (initial-lp-tokens (sqrti (* stx-amount btc-amount)))
        )
            ;; Mint LP tokens to provider
            (try! (ft-mint? btc-harvest-lp initial-lp-tokens tx-sender))

            ;; Update reserves
            (var-set total-stx-reserve stx-amount)
            (var-set total-btc-reserve btc-amount)
            (var-set total-lp-supply initial-lp-tokens)
            (var-set pool-initialized true)
            (var-set last-reward-block stacks-block-height)

            ;; Record provider position
            (map-set liquidity-providers tx-sender {
                lp-tokens: initial-lp-tokens,
                stx-deposited: stx-amount,
                btc-deposited: btc-amount
            })

            (ok initial-lp-tokens)
        )
    )
)

;; Add liquidity to the pool
(define-public (add-liquidity (stx-amount uint) (min-lp-tokens uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> stx-amount u0) ERR-INVALID-AMOUNT)

        (let (
            (stx-reserve (var-get total-stx-reserve))
            (btc-reserve (var-get total-btc-reserve))
            (lp-supply (var-get total-lp-supply))
            ;; Calculate required BTC amount to maintain ratio
            (btc-amount (/ (* stx-amount btc-reserve) stx-reserve))
            ;; Calculate LP tokens to mint
            (lp-tokens-to-mint (/ (* stx-amount lp-supply) stx-reserve))
        )
            ;; Check slippage
            (asserts! (>= lp-tokens-to-mint min-lp-tokens) ERR-SLIPPAGE-TOO-HIGH)

            ;; Transfer STX to contract
            (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))

            ;; Mint LP tokens
            (try! (ft-mint? btc-harvest-lp lp-tokens-to-mint tx-sender))

            ;; Update reserves
            (var-set total-stx-reserve (+ stx-reserve stx-amount))
            (var-set total-btc-reserve (+ btc-reserve btc-amount))
            (var-set total-lp-supply (+ lp-supply lp-tokens-to-mint))

            ;; Update provider position
            (let (
                (current-position (default-to
                    { lp-tokens: u0, stx-deposited: u0, btc-deposited: u0 }
                    (map-get? liquidity-providers tx-sender)
                ))
            )
                (map-set liquidity-providers tx-sender {
                    lp-tokens: (+ (get lp-tokens current-position) lp-tokens-to-mint),
                    stx-deposited: (+ (get stx-deposited current-position) stx-amount),
                    btc-deposited: (+ (get btc-deposited current-position) btc-amount)
                })
            )

            (ok { lp-tokens: lp-tokens-to-mint, btc-required: btc-amount })
        )
    )
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (lp-amount uint) (min-stx uint) (min-btc uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> lp-amount u0) ERR-INVALID-AMOUNT)

        (let (
            (stx-reserve (var-get total-stx-reserve))
            (btc-reserve (var-get total-btc-reserve))
            (lp-supply (var-get total-lp-supply))
            ;; Calculate amounts to return
            (stx-to-return (/ (* lp-amount stx-reserve) lp-supply))
            (btc-to-return (/ (* lp-amount btc-reserve) lp-supply))
        )
            ;; Check slippage
            (asserts! (>= stx-to-return min-stx) ERR-SLIPPAGE-TOO-HIGH)
            (asserts! (>= btc-to-return min-btc) ERR-SLIPPAGE-TOO-HIGH)

            ;; Burn LP tokens
            (try! (ft-burn? btc-harvest-lp lp-amount tx-sender))

            ;; Transfer STX back to user
            (try! (as-contract (stx-transfer? stx-to-return tx-sender (get-caller))))

            ;; Update reserves
            (var-set total-stx-reserve (- stx-reserve stx-to-return))
            (var-set total-btc-reserve (- btc-reserve btc-to-return))
            (var-set total-lp-supply (- lp-supply lp-amount))

            ;; Update provider position
            (let (
                (current-position (default-to
                    { lp-tokens: u0, stx-deposited: u0, btc-deposited: u0 }
                    (map-get? liquidity-providers tx-sender)
                ))
            )
                (map-set liquidity-providers tx-sender {
                    lp-tokens: (- (get lp-tokens current-position) lp-amount),
                    stx-deposited: (- (get stx-deposited current-position) stx-to-return),
                    btc-deposited: (- (get btc-deposited current-position) btc-to-return)
                })
            )

            (ok { stx-returned: stx-to-return, btc-returned: btc-to-return })
        )
    )
)

;; Swap STX for BTC (simulated)
(define-public (swap-stx-for-btc (stx-amount uint) (min-btc-out uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> stx-amount u0) ERR-INVALID-AMOUNT)

        (let (
            (stx-reserve (var-get total-stx-reserve))
            (btc-reserve (var-get total-btc-reserve))
            ;; Calculate fee
            (fee (/ (* stx-amount SWAP-FEE) FEE-DENOMINATOR))
            (stx-amount-after-fee (- stx-amount fee))
            ;; AMM formula: x * y = k
            ;; btc-out = (btc-reserve * stx-in) / (stx-reserve + stx-in)
            (btc-out (/ (* btc-reserve stx-amount-after-fee) (+ stx-reserve stx-amount-after-fee)))
        )
            ;; Check slippage
            (asserts! (>= btc-out min-btc-out) ERR-SLIPPAGE-TOO-HIGH)
            (asserts! (< btc-out btc-reserve) ERR-POOL-EMPTY)

            ;; Transfer STX to contract
            (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))

            ;; Update reserves
            (var-set total-stx-reserve (+ stx-reserve stx-amount))
            (var-set total-btc-reserve (- btc-reserve btc-out))

            (ok { btc-out: btc-out, fee-paid: fee })
        )
    )
)

;; Swap BTC for STX (simulated - BTC represented as internal balance)
(define-public (swap-btc-for-stx (btc-amount uint) (min-stx-out uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> btc-amount u0) ERR-INVALID-AMOUNT)

        (let (
            (stx-reserve (var-get total-stx-reserve))
            (btc-reserve (var-get total-btc-reserve))
            ;; Calculate fee
            (fee (/ (* btc-amount SWAP-FEE) FEE-DENOMINATOR))
            (btc-amount-after-fee (- btc-amount fee))
            ;; AMM formula
            (stx-out (/ (* stx-reserve btc-amount-after-fee) (+ btc-reserve btc-amount-after-fee)))
        )
            ;; Check slippage
            (asserts! (>= stx-out min-stx-out) ERR-SLIPPAGE-TOO-HIGH)
            (asserts! (< stx-out stx-reserve) ERR-POOL-EMPTY)

            ;; Transfer STX to user
            (try! (as-contract (stx-transfer? stx-out tx-sender tx-sender)))

            ;; Update reserves
            (var-set total-stx-reserve (- stx-reserve stx-out))
            (var-set total-btc-reserve (+ btc-reserve btc-amount))

            (ok { stx-out: stx-out, fee-paid: fee })
        )
    )
)

;; Stake LP tokens for yield farming
(define-public (stake-lp-tokens (amount uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)

        ;; Update rewards before staking
        (try! (update-rewards))

        (let (
            (current-position (default-to
                { staked-amount: u0, reward-debt: u0, pending-rewards: u0, last-stake-block: u0 }
                (map-get? staking-positions tx-sender)
            ))
            (acc-reward-per-share (var-get accumulated-reward-per-share))
            ;; Calculate pending rewards for existing stake
            (pending (if (> (get staked-amount current-position) u0)
                (- (/ (* (get staked-amount current-position) acc-reward-per-share) u1000000000000)
                   (get reward-debt current-position))
                u0
            ))
            (new-staked-amount (+ (get staked-amount current-position) amount))
        )
            ;; Transfer LP tokens to contract
            (try! (ft-transfer? btc-harvest-lp amount tx-sender (as-contract tx-sender)))

            ;; Update staking position
            (map-set staking-positions tx-sender {
                staked-amount: new-staked-amount,
                reward-debt: (/ (* new-staked-amount acc-reward-per-share) u1000000000000),
                pending-rewards: (+ (get pending-rewards current-position) pending),
                last-stake-block: stacks-block-height
            })

            ;; Update total staked
            (var-set total-staked-lp (+ (var-get total-staked-lp) amount))

            (ok { staked: amount, pending-rewards: pending })
        )
    )
)

;; Unstake LP tokens
(define-public (unstake-lp-tokens (amount uint))
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)

        ;; Update rewards before unstaking
        (try! (update-rewards))

        (let (
            (current-position (unwrap! (map-get? staking-positions tx-sender) ERR-NO-STAKE))
            (acc-reward-per-share (var-get accumulated-reward-per-share))
        )
            (asserts! (>= (get staked-amount current-position) amount) ERR-INSUFFICIENT-BALANCE)

            (let (
                ;; Calculate pending rewards
                (pending (- (/ (* (get staked-amount current-position) acc-reward-per-share) u1000000000000)
                           (get reward-debt current-position)))
                (new-staked-amount (- (get staked-amount current-position) amount))
            )
                ;; Transfer LP tokens back to user
                (try! (as-contract (ft-transfer? btc-harvest-lp amount tx-sender (get-caller))))

                ;; Update staking position
                (map-set staking-positions tx-sender {
                    staked-amount: new-staked-amount,
                    reward-debt: (/ (* new-staked-amount acc-reward-per-share) u1000000000000),
                    pending-rewards: (+ (get pending-rewards current-position) pending),
                    last-stake-block: stacks-block-height
                })

                ;; Update total staked
                (var-set total-staked-lp (- (var-get total-staked-lp) amount))

                (ok { unstaked: amount, pending-rewards: pending })
            )
        )
    )
)

;; Claim accumulated rewards
(define-public (claim-rewards)
    (begin
        (asserts! (var-get pool-initialized) ERR-NOT-INITIALIZED)

        ;; Update rewards before claiming
        (try! (update-rewards))

        (let (
            (current-position (unwrap! (map-get? staking-positions tx-sender) ERR-NO-STAKE))
            (acc-reward-per-share (var-get accumulated-reward-per-share))
            ;; Calculate all pending rewards
            (pending-from-stake (if (> (get staked-amount current-position) u0)
                (- (/ (* (get staked-amount current-position) acc-reward-per-share) u1000000000000)
                   (get reward-debt current-position))
                u0
            ))
            (total-rewards (+ (get pending-rewards current-position) pending-from-stake))
        )
            (asserts! (> total-rewards u0) ERR-INVALID-AMOUNT)

            ;; Mint reward tokens to user
            (try! (ft-mint? harvest-reward total-rewards tx-sender))

            ;; Update staking position
            (map-set staking-positions tx-sender {
                staked-amount: (get staked-amount current-position),
                reward-debt: (/ (* (get staked-amount current-position) acc-reward-per-share) u1000000000000),
                pending-rewards: u0,
                last-stake-block: stacks-block-height
            })

            (ok { rewards-claimed: total-rewards })
        )
    )
)

;; Update reward calculations
(define-public (update-rewards)
    (begin
        ;; This assert ensures the response type has a determinate error type
        (asserts! true ERR-NOT-INITIALIZED)
        (if (> (var-get total-staked-lp) u0)
            (let (
                (blocks-elapsed (- stacks-block-height (var-get last-reward-block)))
                (total-rewards (* blocks-elapsed REWARD-RATE-PER-BLOCK))
                (reward-per-share-increase (/ (* total-rewards u1000000000000) (var-get total-staked-lp)))
            )
                (var-set accumulated-reward-per-share
                    (+ (var-get accumulated-reward-per-share) reward-per-share-increase))
                (var-set last-reward-block stacks-block-height)
                (ok true)
            )
            (begin
                (var-set last-reward-block stacks-block-height)
                (ok true)
            )
        )
    )
)

;; read only functions

;; Get pool reserves
(define-read-only (get-pool-info)
    {
        stx-reserve: (var-get total-stx-reserve),
        btc-reserve: (var-get total-btc-reserve),
        lp-supply: (var-get total-lp-supply),
        total-staked: (var-get total-staked-lp),
        initialized: (var-get pool-initialized)
    }
)

;; Get liquidity provider position
(define-read-only (get-provider-position (provider principal))
    (map-get? liquidity-providers provider)
)

;; Get staking position
(define-read-only (get-staking-position (staker principal))
    (map-get? staking-positions staker)
)

;; Calculate pending rewards for a staker
(define-read-only (get-pending-rewards (staker principal))
    (let (
        (position (default-to
            { staked-amount: u0, reward-debt: u0, pending-rewards: u0, last-stake-block: u0 }
            (map-get? staking-positions staker)
        ))
        (acc-reward-per-share (var-get accumulated-reward-per-share))
        (total-staked (var-get total-staked-lp))
    )
        (if (and (> (get staked-amount position) u0) (> total-staked u0))
            (let (
                (blocks-elapsed (- stacks-block-height (var-get last-reward-block)))
                (total-rewards (* blocks-elapsed REWARD-RATE-PER-BLOCK))
                (reward-per-share-increase (/ (* total-rewards u1000000000000) total-staked))
                (updated-acc-reward (+ acc-reward-per-share reward-per-share-increase))
                (pending-from-stake (- (/ (* (get staked-amount position) updated-acc-reward) u1000000000000)
                                      (get reward-debt position)))
            )
                (+ (get pending-rewards position) pending-from-stake)
            )
            (get pending-rewards position)
        )
    )
)

;; Get swap quote for STX to BTC
(define-read-only (get-stx-to-btc-quote (stx-amount uint))
    (let (
        (stx-reserve (var-get total-stx-reserve))
        (btc-reserve (var-get total-btc-reserve))
        (fee (/ (* stx-amount SWAP-FEE) FEE-DENOMINATOR))
        (stx-amount-after-fee (- stx-amount fee))
    )
        (if (> stx-reserve u0)
            (ok {
                btc-out: (/ (* btc-reserve stx-amount-after-fee) (+ stx-reserve stx-amount-after-fee)),
                fee: fee
            })
            ERR-POOL-EMPTY
        )
    )
)

;; Get swap quote for BTC to STX
(define-read-only (get-btc-to-stx-quote (btc-amount uint))
    (let (
        (stx-reserve (var-get total-stx-reserve))
        (btc-reserve (var-get total-btc-reserve))
        (fee (/ (* btc-amount SWAP-FEE) FEE-DENOMINATOR))
        (btc-amount-after-fee (- btc-amount fee))
    )
        (if (> btc-reserve u0)
            (ok {
                stx-out: (/ (* stx-reserve btc-amount-after-fee) (+ btc-reserve btc-amount-after-fee)),
                fee: fee
            })
            ERR-POOL-EMPTY
        )
    )
)

;; Get current exchange rate
(define-read-only (get-exchange-rate)
    (let (
        (stx-reserve (var-get total-stx-reserve))
        (btc-reserve (var-get total-btc-reserve))
    )
        (if (and (> stx-reserve u0) (> btc-reserve u0))
            (ok {
                stx-per-btc: (/ (* stx-reserve u1000000) btc-reserve),
                btc-per-stx: (/ (* btc-reserve u1000000) stx-reserve)
            })
            ERR-POOL-EMPTY
        )
    )
)

