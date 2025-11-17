(define-fungible-token solar-token)

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_DEVICE_NOT_FOUND (err u103))
(define-constant ERR_DEVICE_INACTIVE (err u104))
(define-constant ERR_PAYMENT_EXPIRED (err u105))
(define-constant ERR_ALREADY_PAID (err u106))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant DAILY_RATE u100)
(define-constant BLOCKS_PER_DAY u144)
(define-constant MAX_DEVICES u1000)

(define-data-var device-counter uint u0)
(define-data-var total-energy-consumed uint u0)
(define-data-var contract-balance uint u0)

(define-map devices
  uint
  {
    owner: principal,
    daily-rate: uint,
    last-payment-block: uint,
    active: bool,
    total-consumed: uint,
  }
)

(define-map user-devices
  principal
  (list 10 uint)
)

(define-map payment-history
  {
    device-id: uint,
    block: uint,
  }
  {
    amount: uint,
    payer: principal,
    timestamp: uint,
  }
)

(define-map energy-credits
  {
    device-id: uint,
    day: uint,
  }
  uint
)

(define-map user-balances
  principal
  uint
)

(define-map daily-consumption
  {
    device: principal,
    day: uint,
  }
  uint
)

(define-map device-efficiency
  principal
  uint
)

(define-map device-streak
  principal
  uint
)

(define-map device-last-day
  principal
  uint
)

(define-data-var reward-pool uint u1000000)
(define-data-var leaderboard (list 10 {
  device: principal,
  score: uint,
}) (list))

(define-private (get-current-day)
  (/ stacks-block-height BLOCKS_PER_DAY)
)

(define-private (is-payment-due (device-id uint))
  (let (
      (device (unwrap! (map-get? devices device-id) false))
      (current-day (get-current-day))
      (last-payment-day (/ (get last-payment-block device) BLOCKS_PER_DAY))
    )
    (< last-payment-day current-day)
  )
)

(define-private (calculate-energy-credits
    (payment-amount uint)
    (daily-rate uint)
  )
  (/ (* payment-amount u24) daily-rate)
)

(define-private (update-device-payment
    (device-id uint)
    (amount uint)
  )
  (match (map-get? devices device-id)
    device (let ((new-total (+ (get total-consumed device) amount)))
      (map-set devices device-id
        (merge device {
          last-payment-block: stacks-block-height,
          total-consumed: new-total,
        })
      )
      true
    )
    false
  )
)

(define-private (add-energy-credits
    (device-id uint)
    (credits uint)
  )
  (let (
      (current-day (get-current-day))
      (existing-credits (default-to u0
        (map-get? energy-credits {
          device-id: device-id,
          day: current-day,
        })
      ))
    )
    (map-set energy-credits {
      device-id: device-id,
      day: current-day,
    }
      (+ existing-credits credits)
    )
  )
)

(define-private (compute-efficiency (device principal))
  (let (
      (current-day (get-current-day))
      (day1 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u1),
        })
      ))
      (day2 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u2),
        })
      ))
      (day3 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u3),
        })
      ))
      (day4 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u4),
        })
      ))
      (day5 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u5),
        })
      ))
      (day6 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u6),
        })
      ))
      (day7 (default-to u0
        (map-get? daily-consumption {
          device: device,
          day: (- current-day u7),
        })
      ))
      (day-list (list day1 day2 day3 day4 day5 day6 day7))
      (max-val (max-value day-list u0))
      (min-val (min-value day-list max-val))
      (variance (- max-val min-val))
      (efficiency-score (/ u1000 (+ u1 variance)))
    )
    (map-set device-efficiency device efficiency-score)
    (update-leaderboard device efficiency-score)
    efficiency-score
  )
)

(define-private (update-streak
    (device principal)
    (day uint)
    (score uint)
  )
  (let (
      (last-day (default-to u0 (map-get? device-last-day device)))
      (current-streak (default-to u0 (map-get? device-streak device)))
      (is-consecutive (is-eq day (+ last-day u1)))
      (is-efficient (>= score u800))
      (new-streak (if (and is-consecutive is-efficient)
        (+ current-streak u1)
        u0
      ))
      (multiplier (+ u1 (/ new-streak u10)))
    )
    (map-set device-streak device new-streak)
    (map-set device-last-day device day)
    multiplier
  )
)

(define-private (update-rewards
    (device principal)
    (multiplier uint)
  )
  (let (
      (base-reward u10)
      (reward (* base-reward multiplier))
      (current-pool (var-get reward-pool))
    )
    (if (>= current-pool reward)
      (begin
        (var-set reward-pool (- current-pool reward))
        (unwrap-panic (as-contract (ft-transfer? solar-token reward (as-contract tx-sender) device)))
        true
      )
      false
    )
  )
)

(define-private (update-leaderboard
    (device principal)
    (score uint)
  )
  (let (
      (current-board (var-get leaderboard))
      (new-entry {
        device: device,
        score: score,
      })
      (updated-board (unwrap-panic (as-max-len? (append current-board new-entry) u10)))
    )
    (var-set leaderboard (sort-leaderboard updated-board))
  )
)

(define-private (sort-leaderboard (board (list 10 {
  device: principal,
  score: uint,
})))
  board
)

(define-private (min-value
    (lst (list 7 uint))
    (initial uint)
  )
  (fold min-helper lst initial)
)

(define-private (max-value
    (lst (list 7 uint))
    (initial uint)
  )
  (fold max-helper lst initial)
)

(define-private (min-helper
    (current uint)
    (acc uint)
  )
  (if (< current acc)
    current
    acc
  )
)

(define-private (max-helper
    (current uint)
    (acc uint)
  )
  (if (> current acc)
    current
    acc
  )
)

(define-public (register-device (daily-rate uint))
  (let (
      (device-id (+ (var-get device-counter) u1))
      (user-device-list (default-to (list) (map-get? user-devices tx-sender)))
    )
    (asserts! (< device-id MAX_DEVICES) ERR_DEVICE_NOT_FOUND)
    (asserts! (> daily-rate u0) ERR_INVALID_AMOUNT)

    (map-set devices device-id {
      owner: tx-sender,
      daily-rate: daily-rate,
      last-payment-block: u0,
      active: true,
      total-consumed: u0,
    })

    (map-set user-devices tx-sender
      (unwrap! (as-max-len? (append user-device-list device-id) u10)
        ERR_DEVICE_NOT_FOUND
      ))

    (var-set device-counter device-id)
    (ok device-id)
  )
)

(define-public (make-payment
    (device-id uint)
    (amount uint)
  )
  (let (
      (device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND))
      (user-balance (default-to u0 (map-get? user-balances tx-sender)))
      (credits (calculate-energy-credits amount (get daily-rate device)))
    )
    (asserts! (get active device) ERR_DEVICE_INACTIVE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= user-balance amount) ERR_INSUFFICIENT_FUNDS)
    (asserts! (is-payment-due device-id) ERR_ALREADY_PAID)

    (map-set user-balances tx-sender (- user-balance amount))
    (var-set contract-balance (+ (var-get contract-balance) amount))

    (asserts! (update-device-payment device-id amount) ERR_DEVICE_NOT_FOUND)
    (add-energy-credits device-id credits)

    (map-set payment-history {
      device-id: device-id,
      block: stacks-block-height,
    } {
      amount: amount,
      payer: tx-sender,
      timestamp: stacks-block-height,
    })

    (var-set total-energy-consumed (+ (var-get total-energy-consumed) amount))
    (ok credits)
  )
)

(define-public (deposit-tokens (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances tx-sender))))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)

    (try! (ft-transfer? solar-token amount tx-sender (as-contract tx-sender)))
    (map-set user-balances tx-sender (+ current-balance amount))
    (ok true)
  )
)

(define-public (withdraw-tokens (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances tx-sender))))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)

    (map-set user-balances tx-sender (- current-balance amount))
    (try! (as-contract (ft-transfer? solar-token amount tx-sender tx-sender)))
    (ok true)
  )
)

(define-public (toggle-device-status (device-id uint))
  (let ((device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner device)) ERR_UNAUTHORIZED)

    (map-set devices device-id
      (merge device { active: (not (get active device)) })
    )
    (ok (not (get active device)))
  )
)

(define-public (mint-tokens
    (recipient principal)
    (amount uint)
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ft-mint? solar-token amount recipient)
  )
)

(define-public (transfer-ownership
    (device-id uint)
    (new-owner principal)
  )
  (let ((device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner device)) ERR_UNAUTHORIZED)

    (map-set devices device-id (merge device { owner: new-owner }))
    (ok true)
  )
)

(define-public (record-consumption
    (device-principal principal)
    (day uint)
    (kwh uint)
  )
  (let (
      (last-day (default-to u0 (map-get? device-last-day device-principal)))
      (current-consumption (default-to u0
        (map-get? daily-consumption {
          device: device-principal,
          day: day,
        })
      ))
    )
    (asserts! (is-eq tx-sender device-principal) ERR_UNAUTHORIZED)
    (asserts! (> kwh u0) ERR_INVALID_AMOUNT)
    (asserts! (> day last-day) ERR_INVALID_AMOUNT)

    (map-set daily-consumption {
      device: device-principal,
      day: day,
    }
      kwh
    )

    (if (> last-day u0)
      (let (
          (efficiency-score (compute-efficiency device-principal))
          (multiplier (update-streak device-principal day efficiency-score))
        )
        (update-rewards device-principal multiplier)
      )
      false
    )

    (ok true)
  )
)

(define-read-only (get-device-info (device-id uint))
  (map-get? devices device-id)
)

(define-read-only (get-user-devices (user principal))
  (map-get? user-devices user)
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user))
)

(define-read-only (get-energy-credits
    (device-id uint)
    (day uint)
  )
  (default-to u0
    (map-get? energy-credits {
      device-id: device-id,
      day: day,
    })
  )
)

(define-read-only (get-current-energy-credits (device-id uint))
  (get-energy-credits device-id (get-current-day))
)

(define-read-only (get-payment-history
    (device-id uint)
    (block uint)
  )
  (map-get? payment-history {
    device-id: device-id,
    block: block,
  })
)

(define-read-only (is-device-active (device-id uint))
  (match (map-get? devices device-id)
    device (get active device)
    false
  )
)

(define-read-only (get-daily-rate (device-id uint))
  (match (map-get? devices device-id)
    device (get daily-rate device)
    u0
  )
)

(define-read-only (check-payment-status (device-id uint))
  (match (map-get? devices device-id)
    device (let (
        (current-day (get-current-day))
        (last-payment-day (/ (get last-payment-block device) BLOCKS_PER_DAY))
      )
      (some {
        payment-due: (< last-payment-day current-day),
        last-payment-day: last-payment-day,
        current-day: current-day,
      })
    )
    none
  )
)

(define-read-only (get-contract-stats)
  {
    total-devices: (var-get device-counter),
    total-energy-consumed: (var-get total-energy-consumed),
    contract-balance: (var-get contract-balance),
    current-block: stacks-block-height,
    current-day: (get-current-day),
  }
)

(define-read-only (get-token-name)
  "Solar Token"
)

(define-read-only (get-token-symbol)
  "SOL"
)

(define-read-only (get-token-decimals)
  u6
)

(define-read-only (get-token-uri)
  (ok (some "https://solarpay.energy/token-metadata.json"))
)

(define-read-only (get-total-supply)
  (ft-get-supply solar-token)
)

(define-read-only (get-balance (account principal))
  (ft-get-balance solar-token account)
)

(define-read-only (get-consumption
    (device principal)
    (day uint)
  )
  (default-to u0
    (map-get? daily-consumption {
      device: device,
      day: day,
    })
  )
)

(define-read-only (get-efficiency (device principal))
  (default-to u0 (map-get? device-efficiency device))
)

(define-read-only (get-streak (device principal))
  (default-to u0 (map-get? device-streak device))
)

(define-read-only (get-leaderboard)
  (var-get leaderboard)
)

(define-read-only (get-reward-pool)
  (var-get reward-pool)
)

(define-constant ERR_SCHEDULE_INACTIVE (err u107))
(define-constant ERR_NO_ACTIVE_SLA (err u108))
(define-constant ERR_INVALID_SLA_TIER (err u109))
(define-constant ERR_COOLDOWN_ACTIVE (err u110))
(define-constant ERR_INVALID_UPTIME (err u111))

(define-constant SLA_TIER_BRONZE u1)
(define-constant SLA_TIER_SILVER u2)
(define-constant SLA_TIER_GOLD u3)

(define-constant BRONZE_MIN_UPTIME u800)
(define-constant SILVER_MIN_UPTIME u950)
(define-constant GOLD_MIN_UPTIME u990)

(define-constant PENALTY_RATE u10)
(define-constant COOLDOWN_BLOCKS u1440)
(define-constant BREACH_ID_COUNTER u0)

(define-map sla-configs
  uint
  {
    tier: uint,
    start-height: uint,
    min-uptime: uint,
    active: bool
  }
)

(define-map sla-metrics
  uint
  {
    breach-count: uint,
    last-claim-height: uint,
    total-breaches: uint
  }
)

(define-map breach-history
  {
    device-id: uint,
    breach-index: uint
  }
  {
    claimed-by: principal,
    penalty-amount: uint,
    claim-height: uint,
    uptime-percent: uint
  }
)

(define-map user-breach-claims
  {
    user: principal,
    device-id: uint
  }
  uint
)

(define-map auto-topups
  uint
  {
    payer: principal,
    amount: uint,
    start-day: uint,
    end-day: uint,
    last-processed-day: uint,
    active: bool
  }
)

(define-public (subscribe-autotopup (device-id uint) (amount uint) (start-day uint) (end-day uint))
  (let
    (
      (device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND))
      (current-day (get-current-day))
    )
    (asserts! (get active device) ERR_DEVICE_INACTIVE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= start-day end-day) ERR_INVALID_AMOUNT)
    (asserts! (>= start-day current-day) ERR_INVALID_AMOUNT)
    (ok (map-set auto-topups device-id {
      payer: tx-sender,
      amount: amount,
      start-day: start-day,
      end-day: end-day,
      last-processed-day: u0,
      active: true
    }))
  )
)

(define-public (cancel-autotopup (device-id uint))
  (let
    (
      (subscription (unwrap! (map-get? auto-topups device-id) ERR_DEVICE_NOT_FOUND))
    )
    (asserts! (is-eq (get payer subscription) tx-sender) ERR_UNAUTHORIZED)
    (ok (map-set auto-topups device-id (merge subscription { active: false })))
  )
)

(define-public (process-autotopup (device-id uint))
  (let
    (
      (subscription (unwrap! (map-get? auto-topups device-id) ERR_DEVICE_NOT_FOUND))
      (device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND))
      (current-day (get-current-day))
      (payer (get payer subscription))
      (amount (get amount subscription))
      (payer-balance (default-to u0 (map-get? user-balances payer)))
      (daily-rate (get daily-rate device))
      (credits (calculate-energy-credits amount daily-rate))
    )
    (asserts! (get active subscription) ERR_SCHEDULE_INACTIVE)
    (asserts! (get active device) ERR_DEVICE_INACTIVE)
    (asserts! (>= current-day (get start-day subscription)) ERR_SCHEDULE_INACTIVE)
    (asserts! (<= current-day (get end-day subscription)) ERR_SCHEDULE_INACTIVE)
    (asserts! (< (get last-processed-day subscription) current-day) ERR_ALREADY_PAID)
    (asserts! (is-payment-due device-id) ERR_ALREADY_PAID)
    (asserts! (>= payer-balance amount) ERR_INSUFFICIENT_FUNDS)
    (map-set user-balances payer (- payer-balance amount))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (asserts! (update-device-payment device-id amount) ERR_DEVICE_NOT_FOUND)
    (add-energy-credits device-id credits)
    (map-set payment-history
      { device-id: device-id, block: stacks-block-height }
      { payer: payer, amount: amount, timestamp: stacks-block-height }
    )
    (map-set auto-topups device-id (merge subscription { last-processed-day: current-day }))
    (var-set total-energy-consumed (+ (var-get total-energy-consumed) amount))
    (ok credits)
  )
)

(define-read-only (get-autotopup (device-id uint))
  (map-get? auto-topups device-id)
)

(define-private (get-min-uptime-for-tier (tier uint))
  (if (is-eq tier SLA_TIER_BRONZE)
    BRONZE_MIN_UPTIME
    (if (is-eq tier SLA_TIER_SILVER)
      SILVER_MIN_UPTIME
      (if (is-eq tier SLA_TIER_GOLD)
        GOLD_MIN_UPTIME
        u0
      )
    )
  )
)

(define-private (calculate-penalty (balance uint))
  (/ (* balance PENALTY_RATE) u100)
)

(define-private (is-cooldown-active (last-claim-height uint))
  (>= (- stacks-block-height last-claim-height) COOLDOWN_BLOCKS)
)

(define-public (set-device-sla (device-id uint) (tier uint))
  (let (
      (device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND))
      (min-uptime (get-min-uptime-for-tier tier))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> min-uptime u0) ERR_INVALID_SLA_TIER)
    
    (map-set sla-configs device-id {
      tier: tier,
      start-height: stacks-block-height,
      min-uptime: min-uptime,
      active: true
    })
    
    (map-set sla-metrics device-id {
      breach-count: u0,
      last-claim-height: u0,
      total-breaches: u0
    })
    
    (ok {
      device-id: device-id,
      tier: tier,
      min-uptime: min-uptime
    })
  )
)

(define-public (claim-sla-breach (device-id uint) (uptime-percent uint))
  (let (
      (device (unwrap! (map-get? devices device-id) ERR_DEVICE_NOT_FOUND))
      (sla (unwrap! (map-get? sla-configs device-id) ERR_NO_ACTIVE_SLA))
      (metrics (default-to { breach-count: u0, last-claim-height: u0, total-breaches: u0 }
        (map-get? sla-metrics device-id)
      ))
      (user-claim (default-to u0
        (map-get? user-breach-claims { user: tx-sender, device-id: device-id })
      ))
      (user-balance (default-to u0 (map-get? user-balances tx-sender)))
      (penalty-amount (calculate-penalty user-balance))
      (new-breach-index (get total-breaches metrics))
    )
    (asserts! (get active sla) ERR_NO_ACTIVE_SLA)
    (asserts! (<= uptime-percent u1000) ERR_INVALID_UPTIME)
    (asserts! (< uptime-percent (get min-uptime sla)) ERR_INVALID_UPTIME)
    (asserts! (is-cooldown-active user-claim) ERR_COOLDOWN_ACTIVE)
    
    (map-set breach-history
      { device-id: device-id, breach-index: new-breach-index }
      {
        claimed-by: tx-sender,
        penalty-amount: penalty-amount,
        claim-height: stacks-block-height,
        uptime-percent: uptime-percent
      }
    )
    
    (map-set user-breach-claims
      { user: tx-sender, device-id: device-id }
      stacks-block-height
    )
    
    (map-set sla-metrics device-id
      (merge metrics {
        breach-count: (+ (get breach-count metrics) u1),
        last-claim-height: stacks-block-height,
        total-breaches: (+ new-breach-index u1)
      })
    )
    
    (map-set user-balances tx-sender (+ user-balance penalty-amount))
    
    (ok {
      breach-index: new-breach-index,
      penalty-amount: penalty-amount,
      uptime-percent: uptime-percent
    })
  )
)

(define-public (verify-breach (device-id uint) (uptime-percent uint))
  (let (
      (sla (unwrap! (map-get? sla-configs device-id) ERR_NO_ACTIVE_SLA))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (get active sla) ERR_NO_ACTIVE_SLA)
    (asserts! (<= uptime-percent u1000) ERR_INVALID_UPTIME)
    (asserts! (< uptime-percent (get min-uptime sla)) ERR_INVALID_UPTIME)
    
    (ok {
      verified: true,
      device-id: device-id,
      uptime-percent: uptime-percent,
      required-uptime: (get min-uptime sla)
    })
  )
)

(define-public (cancel-sla (device-id uint))
  (let (
      (sla (unwrap! (map-get? sla-configs device-id) ERR_NO_ACTIVE_SLA))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (get active sla) ERR_NO_ACTIVE_SLA)
    
    (map-set sla-configs device-id (merge sla { active: false }))
    
    (ok {
      device-id: device-id,
      cancelled-at: stacks-block-height
    })
  )
)

(define-read-only (get-device-sla (device-id uint))
  (map-get? sla-configs device-id)
)

(define-read-only (get-sla-breaches (device-id uint))
  (map-get? sla-metrics device-id)
)

(define-read-only (get-breach-history (device-id uint) (breach-index uint))
  (map-get? breach-history { device-id: device-id, breach-index: breach-index })
)

(define-read-only (get-sla-tier-info (tier uint))
  (let ((min-uptime (get-min-uptime-for-tier tier)))
    (if (> min-uptime u0)
      (ok {
        tier: tier,
        min-uptime: min-uptime
      })
      (err ERR_INVALID_SLA_TIER)
    )
  )
)

(define-read-only (get-user-breach-claim (user principal) (device-id uint))
  (map-get? user-breach-claims { user: user, device-id: device-id })
)
