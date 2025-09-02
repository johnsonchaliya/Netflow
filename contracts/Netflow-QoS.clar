;; QoS Management System for Netflow - Compact Version
;; Epoch-based traffic shaping and service tier management

;; Error constants
(define-constant ERR_QOS_UNAUTHORIZED (err u200))
(define-constant ERR_QOS_INVALID_TIER (err u201))
(define-constant ERR_QOS_INVALID_PARAMS (err u202))
(define-constant ERR_QOS_EPOCH_EXISTS (err u203))
(define-constant ERR_QOS_EPOCH_NOT_FOUND (err u204))

;; Configuration constants
(define-constant EPOCH_BLOCKS u144) ;; ~24 hours
(define-constant THROTTLE_MIN_BPS u5000)
(define-constant THROTTLE_MAX_BPS u10000)
(define-constant AIMD_UP u50)
(define-constant AIMD_DOWN u200)
(define-constant LATENCY_THRESH u100)
(define-constant LOSS_THRESH u1000)
(define-constant MAX_TIERS u16)

;; Helper functions
(define-private (safe-div (a uint) (b uint)) (if (> b u0) (/ a b) u0))
(define-private (clamp (val uint) (min-val uint) (max-val uint))
  (if (< val min-val) min-val (if (> val max-val) max-val val)))
(define-private (min (a uint) (b uint)) (if (< a b) a b))
(define-private (get-epoch) (/ stacks-block-height EPOCH_BLOCKS))

;; Storage maps
(define-map qos-tiers { provider: principal, tier: uint }
  { min: uint, max: uint, weight: uint, priority: bool, throttle-bps: uint })

(define-map provider-epoch { provider: principal, epoch: uint }
  { capacity: uint, sum-min: uint, sum-weight: uint, congested: bool })

(define-map allocation { provider: principal, tier: uint, epoch: uint }
  { alloc: uint, per-cap: uint, active: uint })

(define-map metrics { provider: principal, tier: uint, epoch: uint }
  { usage: uint, latency: uint, loss: uint })

(define-map violations { provider: principal, epoch: uint }
  { count: uint, disputed-at: uint })

;; Public functions

;; Configure QoS tier for provider
(define-public (set-qos-tier (tier uint) (min-bw uint) (max-bw uint) (weight uint) (priority bool))
  (let ((provider tx-sender))
    (asserts! (is-some (contract-call? .Netflow get-provider-info provider)) ERR_QOS_UNAUTHORIZED)
    (asserts! (and (> min-bw u0) (<= min-bw max-bw) (> weight u0) (< tier MAX_TIERS)) ERR_QOS_INVALID_PARAMS)
    (map-set qos-tiers { provider: provider, tier: tier }
      { min: min-bw, max: max-bw, weight: weight, priority: priority, throttle-bps: THROTTLE_MAX_BPS })
    (ok tier)))

;; Adjust throttle rate for tier
(define-public (set-throttle (tier uint) (throttle-bps uint))
  (let ((provider tx-sender))
    (asserts! (is-some (map-get? qos-tiers { provider: provider, tier: tier })) ERR_QOS_INVALID_TIER)
    (let ((clamped (clamp throttle-bps THROTTLE_MIN_BPS THROTTLE_MAX_BPS)))
      (map-set qos-tiers { provider: provider, tier: tier }
        (merge (unwrap-panic (map-get? qos-tiers { provider: provider, tier: tier })) { throttle-bps: clamped }))
      (ok clamped))))

;; Begin epoch - announce capacity
(define-public (begin-epoch (epoch uint) (capacity uint) (sum-min uint) (sum-weight uint))
  (let ((provider tx-sender))
    (asserts! (and (is-eq epoch (get-epoch)) (> capacity u0)) ERR_QOS_INVALID_PARAMS)
    (asserts! (is-none (map-get? provider-epoch { provider: provider, epoch: epoch })) ERR_QOS_EPOCH_EXISTS)
    (map-set provider-epoch { provider: provider, epoch: epoch }
      { capacity: capacity, sum-min: sum-min, sum-weight: sum-weight, congested: false })
    (ok epoch)))

;; Commit tier allocation using weighted guarantees algorithm
(define-public (commit-tier (epoch uint) (tier uint) (active uint))
  (let ((provider tx-sender)
        (tier-info (unwrap! (map-get? qos-tiers { provider: provider, tier: tier }) ERR_QOS_INVALID_TIER))
        (epoch-info (unwrap! (map-get? provider-epoch { provider: provider, epoch: epoch }) ERR_QOS_EPOCH_NOT_FOUND)))
    (let ((capacity (get capacity epoch-info))
          (sum-min (get sum-min epoch-info))
          (sum-weight (get sum-weight epoch-info))
          (tier-min (get min tier-info))
          (tier-max (get max tier-info))
          (tier-weight (get weight tier-info))
          (throttle (get throttle-bps tier-info)))
      (let ((raw-alloc (if (<= capacity sum-min)
                         (if (> sum-min u0) (safe-div (* capacity tier-min) sum-min) u0)
                         (let ((residual (- capacity sum-min)))
                           (if (> sum-weight u0) (+ tier-min (safe-div (* residual tier-weight) sum-weight)) tier-min))))
            (alloc (min tier-max raw-alloc))
            (throttled-cap (safe-div (* alloc throttle) THROTTLE_MAX_BPS))
            (per-user-cap (if (> active u0) (safe-div throttled-cap active) u0)))
        (map-set allocation { provider: provider, tier: tier, epoch: epoch }
          { alloc: alloc, per-cap: per-user-cap, active: active })
        (ok per-user-cap)))))

;; Record performance metrics and update congestion state
(define-public (record-metrics (epoch uint) (tier uint) (usage uint) (latency uint) (loss uint))
  (let ((provider tx-sender)
        (alloc-info (unwrap! (map-get? allocation { provider: provider, tier: tier, epoch: epoch }) ERR_QOS_EPOCH_NOT_FOUND)))
    (map-set metrics { provider: provider, tier: tier, epoch: epoch }
      { usage: usage, latency: latency, loss: loss })
    (let ((allocation-amount (get alloc alloc-info))
          (utilization-pct (if (> allocation-amount u0) (safe-div (* usage u100) allocation-amount) u0))
          (is-congested (or (>= utilization-pct u95) (> latency LATENCY_THRESH) (> loss LOSS_THRESH))))
      (map-set provider-epoch { provider: provider, epoch: epoch }
        (merge (unwrap-panic (map-get? provider-epoch { provider: provider, epoch: epoch })) { congested: is-congested }))
      (ok is-congested))))

;; Auto-adjust throttle using AIMD algorithm
(define-public (auto-adjust (provider principal) (epoch uint) (tier uint))
  (let ((epoch-info (unwrap! (map-get? provider-epoch { provider: provider, epoch: epoch }) ERR_QOS_EPOCH_NOT_FOUND))
        (tier-info (unwrap! (map-get? qos-tiers { provider: provider, tier: tier }) ERR_QOS_INVALID_TIER))
        (congested (get congested epoch-info))
        (is-priority (get priority tier-info))
        (current-throttle (get throttle-bps tier-info)))
    (let ((new-throttle (if (and congested (not is-priority))
                          (clamp (- current-throttle AIMD_DOWN) THROTTLE_MIN_BPS THROTTLE_MAX_BPS)
                          (clamp (+ current-throttle AIMD_UP) THROTTLE_MIN_BPS THROTTLE_MAX_BPS))))
      (map-set qos-tiers { provider: provider, tier: tier }
        (merge tier-info { throttle-bps: new-throttle }))
      (ok new-throttle))))

;; Dispute epoch allocation correctness
(define-public (dispute-epoch (provider principal) (epoch uint) (active-snapshot (list 16 { tier: uint, active: uint })))
  (let ((epoch-info (unwrap! (map-get? provider-epoch { provider: provider, epoch: epoch }) ERR_QOS_EPOCH_NOT_FOUND))
        (stated-sum-min (get sum-min epoch-info))
        (stated-sum-weight (get sum-weight epoch-info))
        (computed-sums (fold compute-sums active-snapshot { sum-min: u0, sum-weight: u0, provider: provider }))
        (actual-sum-min (get sum-min computed-sums))
        (actual-sum-weight (get sum-weight computed-sums)))
    (if (or (not (is-eq stated-sum-min actual-sum-min)) (not (is-eq stated-sum-weight actual-sum-weight)))
      (begin
        (map-set violations { provider: provider, epoch: epoch } { count: u1, disputed-at: stacks-block-height })
        (ok false))
      (ok true))))

;; Helper for dispute computation
(define-private (compute-sums (tier-data { tier: uint, active: uint })
                              (acc { sum-min: uint, sum-weight: uint, provider: principal }))
  (let ((tier-info (map-get? qos-tiers { provider: (get provider acc), tier: (get tier tier-data) }))
        (active-count (get active tier-data)))
    (if (and (is-some tier-info) (> active-count u0))
      { sum-min: (+ (get sum-min acc) (get min (unwrap-panic tier-info))),
        sum-weight: (+ (get sum-weight acc) (get weight (unwrap-panic tier-info))),
        provider: (get provider acc) }
      acc)))

;; Read-only functions

(define-read-only (get-allocation (provider principal) (epoch uint) (tier uint))
  (map-get? allocation { provider: provider, tier: tier, epoch: epoch }))

(define-read-only (get-per-user-cap (provider principal) (epoch uint) (tier uint) (active uint))
  (match (map-get? allocation { provider: provider, tier: tier, epoch: epoch })
    alloc-info (get per-cap alloc-info)
    (let ((tier-info (map-get? qos-tiers { provider: provider, tier: tier }))
          (epoch-info (map-get? provider-epoch { provider: provider, epoch: epoch })))
      (if (and (is-some tier-info) (is-some epoch-info))
        (let ((throttle (get throttle-bps (unwrap-panic tier-info)))
              (tier-min (get min (unwrap-panic tier-info))))
          (if (> active u0) (safe-div (* tier-min throttle) (* active THROTTLE_MAX_BPS)) u0))
        u0))))

(define-read-only (get-qos-tier (provider principal) (tier uint))
  (map-get? qos-tiers { provider: provider, tier: tier }))

(define-read-only (get-epoch-info (provider principal) (epoch uint))
  (map-get? provider-epoch { provider: provider, epoch: epoch }))

(define-read-only (get-tier-metrics (provider principal) (tier uint) (epoch uint))
  (map-get? metrics { provider: provider, tier: tier, epoch: epoch }))

(define-read-only (has-violation (provider principal) (epoch uint))
  (is-some (map-get? violations { provider: provider, epoch: epoch })))

(define-read-only (get-current-epoch-id) (get-epoch))
