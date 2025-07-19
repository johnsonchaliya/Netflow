(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_PROVIDER_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_REGISTERED (err u104))
(define-constant ERR_INVALID_RATE (err u105))
(define-constant ERR_SESSION_NOT_FOUND (err u106))
(define-constant ERR_SESSION_EXPIRED (err u107))
(define-constant ERR_INSUFFICIENT_DEPOSIT (err u108))
(define-constant ERR_USAGE_ALREADY_REPORTED (err u109))
(define-constant ERR_INVALID_USAGE_DATA (err u110))
(define-constant ERR_ANALYTICS_NOT_FOUND (err u111))

(define-data-var total-providers uint u0)
(define-data-var total-sessions uint u0)
(define-data-var platform-fee-rate uint u250)
(define-data-var total-data-transferred uint u0)

(define-map providers
  { provider: principal }
  {
    name: (string-ascii 50),
    bandwidth-rate: uint,
    total-earned: uint,
    active: bool,
    reputation-score: uint,
    registered-at: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-map bandwidth-sessions
  { session-id: uint }
  {
    user: principal,
    provider: principal,
    bandwidth-gb: uint,
    rate-per-gb: uint,
    total-cost: uint,
    start-block: uint,
    end-block: uint,
    active: bool,
    paid: bool
  }
)

(define-map user-sessions
  { user: principal }
  { session-ids: (list 100 uint) }
)

(define-map provider-earnings
  { provider: principal }
  { pending-earnings: uint }
)

(define-map session-usage-data
  { session-id: uint }
  {
    actual-data-used-mb: uint,
    data-efficiency-score: uint,
    reported-at: uint,
    reported-by: principal
  }
)

(define-map provider-analytics
  { provider: principal }
  {
    total-data-delivered-mb: uint,
    total-sessions-completed: uint,
    average-efficiency-score: uint,
    uptime-percentage: uint,
    last-activity-block: uint
  }
)

(define-map user-analytics
  { user: principal }
  {
    total-data-consumed-mb: uint,
    total-sessions-used: uint,
    average-session-cost: uint,
    preferred-providers: (list 10 principal),
    last-session-block: uint
  }
)

(define-map daily-platform-stats
  { date-key: uint }
  {
    daily-sessions: uint,
    daily-data-mb: uint,
    daily-revenue: uint,
    active-providers: uint,
    active-users: uint
  }
)

(define-map bandwidth-quality-metrics
  { session-id: uint }
  {
    latency-ms: uint,
    packet-loss-rate: uint,
    connection-stability: uint,
    quality-score: uint
  }
)

(define-public (register-provider (name (string-ascii 50)) (bandwidth-rate uint))
  (let ((provider tx-sender))
    (asserts! (> bandwidth-rate u0) ERR_INVALID_RATE)
    (asserts! (is-none (map-get? providers { provider: provider })) ERR_ALREADY_REGISTERED)
    (map-set providers
      { provider: provider }
      {
        name: name,
        bandwidth-rate: bandwidth-rate,
        total-earned: u0,
        active: true,
        reputation-score: u100,
        registered-at: stacks-block-height
      }
    )
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok true)
  )
)

(define-public (deposit-funds (amount uint))
  (let ((user tx-sender))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount user (as-contract tx-sender)))
    (let ((current-balance (default-to u0 (get balance (map-get? user-balances { user: user })))))
      (map-set user-balances
        { user: user }
        { balance: (+ current-balance amount) }
      )
      (ok amount)
    )
  )
)

(define-public (request-bandwidth (provider principal) (bandwidth-gb uint) (duration-blocks uint))
  (let (
    (user tx-sender)
    (session-id (+ (var-get total-sessions) u1))
    (provider-info (unwrap! (map-get? providers { provider: provider }) ERR_PROVIDER_NOT_FOUND))
    (rate-per-gb (get bandwidth-rate provider-info))
    (total-cost (* bandwidth-gb rate-per-gb))
    (user-balance (default-to u0 (get balance (map-get? user-balances { user: user }))))
  )
    (asserts! (> bandwidth-gb u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_AMOUNT)
    (asserts! (get active provider-info) ERR_PROVIDER_NOT_FOUND)
    (asserts! (>= user-balance total-cost) ERR_INSUFFICIENT_BALANCE)
    
    (map-set user-balances
      { user: user }
      { balance: (- user-balance total-cost) }
    )
    
    (map-set bandwidth-sessions
      { session-id: session-id }
      {
        user: user,
        provider: provider,
        bandwidth-gb: bandwidth-gb,
        rate-per-gb: rate-per-gb,
        total-cost: total-cost,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        active: true,
        paid: false
      }
    )
    
    (let ((current-sessions (default-to (list) (get session-ids (map-get? user-sessions { user: user })))))
      (map-set user-sessions
        { user: user }
        { session-ids: (unwrap! (as-max-len? (append current-sessions session-id) u100) ERR_INVALID_AMOUNT) }
      )
    )
    
    (var-set total-sessions session-id)
    (ok session-id)
  )
)

(define-public (complete-session (session-id uint))
  (let (
    (session (unwrap! (map-get? bandwidth-sessions { session-id: session-id }) ERR_SESSION_NOT_FOUND))
    (provider (get provider session))
    (total-cost (get total-cost session))
    (platform-fee (/ (* total-cost (var-get platform-fee-rate)) u10000))
    (provider-payment (- total-cost platform-fee))
  )
    (asserts! (is-eq tx-sender provider) ERR_UNAUTHORIZED)
    (asserts! (get active session) ERR_SESSION_NOT_FOUND)
    (asserts! (<= (get end-block session) stacks-block-height) ERR_SESSION_EXPIRED)
    (asserts! (not (get paid session)) ERR_SESSION_NOT_FOUND)
    
    (map-set bandwidth-sessions
      { session-id: session-id }
      (merge session { active: false, paid: true })
    )
    
    (let ((current-earnings (default-to u0 (get pending-earnings (map-get? provider-earnings { provider: provider })))))
      (map-set provider-earnings
        { provider: provider }
        { pending-earnings: (+ current-earnings provider-payment) }
      )
    )
    
    (let ((provider-info (unwrap! (map-get? providers { provider: provider }) ERR_PROVIDER_NOT_FOUND)))
      (map-set providers
        { provider: provider }
        (merge provider-info { total-earned: (+ (get total-earned provider-info) provider-payment) })
      )
    )
    
    (ok provider-payment)
  )
)

(define-public (withdraw-earnings)
  (let (
    (provider tx-sender)
    (earnings (default-to u0 (get pending-earnings (map-get? provider-earnings { provider: provider }))))
  )
    (asserts! (> earnings u0) ERR_INSUFFICIENT_BALANCE)
    (map-set provider-earnings
      { provider: provider }
      { pending-earnings: u0 }
    )
    (try! (as-contract (stx-transfer? earnings tx-sender provider)))
    (ok earnings)
  )
)

(define-public (withdraw-balance (amount uint))
  (let (
    (user tx-sender)
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: user }))))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_BALANCE)
    (map-set user-balances
      { user: user }
      { balance: (- current-balance amount) }
    )
    (try! (as-contract (stx-transfer? amount tx-sender user)))
    (ok amount)
  )
)

(define-public (update-provider-status (active bool))
  (let ((provider tx-sender))
    (let ((provider-info (unwrap! (map-get? providers { provider: provider }) ERR_PROVIDER_NOT_FOUND)))
      (map-set providers
        { provider: provider }
        (merge provider-info { active: active })
      )
      (ok active)
    )
  )
)

(define-public (update-bandwidth-rate (new-rate uint))
  (let ((provider tx-sender))
    (asserts! (> new-rate u0) ERR_INVALID_RATE)
    (let ((provider-info (unwrap! (map-get? providers { provider: provider }) ERR_PROVIDER_NOT_FOUND)))
      (map-set providers
        { provider: provider }
        (merge provider-info { bandwidth-rate: new-rate })
      )
      (ok new-rate)
    )
  )
)

(define-read-only (get-provider-info (provider principal))
  (map-get? providers { provider: provider })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-session-info (session-id uint))
  (map-get? bandwidth-sessions { session-id: session-id })
)

(define-read-only (get-user-sessions (user principal))
  (default-to (list) (get session-ids (map-get? user-sessions { user: user })))
)

(define-read-only (get-provider-earnings (provider principal))
  (default-to u0 (get pending-earnings (map-get? provider-earnings { provider: provider })))
)

(define-read-only (get-total-providers)
  (var-get total-providers)
)

(define-read-only (get-total-sessions)
  (var-get total-sessions)
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (is-session-active (session-id uint))
  (match (map-get? bandwidth-sessions { session-id: session-id })
    session (and (get active session) (> (get end-block session) stacks-block-height))
    false
  )
)

(define-public (report-data-usage (session-id uint) (actual-data-used-mb uint) (latency-ms uint) (packet-loss-rate uint))
  (let (
    (session (unwrap! (map-get? bandwidth-sessions { session-id: session-id }) ERR_SESSION_NOT_FOUND))
    (provider (get provider session))
    (user (get user session))
    (bandwidth-gb (get bandwidth-gb session))
    (bandwidth-mb (* bandwidth-gb u1024))
    (efficiency-score (if (> actual-data-used-mb bandwidth-mb) u0 (/ (* (- bandwidth-mb actual-data-used-mb) u100) bandwidth-mb)))
    (quality-score (calculate-quality-score latency-ms packet-loss-rate))
    (date-key (/ stacks-block-height u144))
  )
    (asserts! (is-eq tx-sender provider) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? session-usage-data { session-id: session-id })) ERR_USAGE_ALREADY_REPORTED)
    (asserts! (> actual-data-used-mb u0) ERR_INVALID_USAGE_DATA)
    (asserts! (get paid session) ERR_SESSION_NOT_FOUND)
    
    (map-set session-usage-data
      { session-id: session-id }
      {
        actual-data-used-mb: actual-data-used-mb,
        data-efficiency-score: efficiency-score,
        reported-at: stacks-block-height,
        reported-by: provider
      }
    )
    
    (map-set bandwidth-quality-metrics
      { session-id: session-id }
      {
        latency-ms: latency-ms,
        packet-loss-rate: packet-loss-rate,
        connection-stability: (calculate-stability-score latency-ms packet-loss-rate),
        quality-score: quality-score
      }
    )
    
    (unwrap-panic (update-provider-analytics provider actual-data-used-mb efficiency-score))
    (unwrap-panic (update-user-analytics user actual-data-used-mb (get total-cost session) provider))
    (unwrap-panic (update-daily-stats date-key actual-data-used-mb (get total-cost session)))
    (var-set total-data-transferred (+ (var-get total-data-transferred) actual-data-used-mb))
    
    (ok true)
  )
)

(define-private (calculate-quality-score (latency-ms uint) (packet-loss-rate uint))
  (let (
    (latency-score (if (< latency-ms u50) u100 (if (< latency-ms u100) u75 (if (< latency-ms u200) u50 u25))))
    (loss-score (if (< packet-loss-rate u1) u100 (if (< packet-loss-rate u3) u75 (if (< packet-loss-rate u5) u50 u25))))
  )
    (/ (+ latency-score loss-score) u2)
  )
)

(define-private (calculate-stability-score (latency-ms uint) (packet-loss-rate uint))
  (let (
    (stability-base u100)
    (latency-penalty (if (> latency-ms u100) (if (< (/ latency-ms u10) u30) (/ latency-ms u10) u30) u0))
    (loss-penalty (* packet-loss-rate u5))
  )
    (if (> (+ latency-penalty loss-penalty) stability-base) 
      u0 
      (- stability-base (+ latency-penalty loss-penalty))
    )
  )
)

(define-private (update-provider-analytics (provider principal) (data-delivered-mb uint) (efficiency-score uint))
  (let (
    (current-analytics (map-get? provider-analytics { provider: provider }))
    (total-data (+ (default-to u0 (get total-data-delivered-mb current-analytics)) data-delivered-mb))
    (total-sessions-completed (+ (default-to u0 (get total-sessions-completed current-analytics)) u1))
    (current-avg-efficiency (default-to u0 (get average-efficiency-score current-analytics)))
    (new-avg-efficiency (/ (+ (* current-avg-efficiency (- total-sessions-completed u1)) efficiency-score) total-sessions-completed))
  )
    (map-set provider-analytics
      { provider: provider }
      {
        total-data-delivered-mb: total-data,
        total-sessions-completed: total-sessions-completed,
        average-efficiency-score: new-avg-efficiency,
        uptime-percentage: (calculate-uptime-percentage provider),
        last-activity-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-private (update-user-analytics (user principal) (data-consumed-mb uint) (session-cost uint) (provider principal))
  (let (
    (current-analytics (map-get? user-analytics { user: user }))
    (total-data (+ (default-to u0 (get total-data-consumed-mb current-analytics)) data-consumed-mb))
    (total-user-sessions (+ (default-to u0 (get total-sessions-used current-analytics)) u1))
    (current-total-cost (* (default-to u0 (get average-session-cost current-analytics)) (- total-user-sessions u1)))
    (new-avg-cost (/ (+ current-total-cost session-cost) total-user-sessions))
    (current-providers (default-to (list) (get preferred-providers current-analytics)))
    (updated-providers (add-to-preferred-providers current-providers provider))
  )
    (map-set user-analytics
      { user: user }
      {
        total-data-consumed-mb: total-data,
        total-sessions-used: total-user-sessions,
        average-session-cost: new-avg-cost,
        preferred-providers: updated-providers,
        last-session-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-private (add-to-preferred-providers (current-list (list 10 principal)) (provider principal))
  (if (is-some (index-of current-list provider))
    current-list
    (match (as-max-len? (append current-list provider) u10)
      updated-list updated-list
      current-list
    )
  )
)

(define-private (update-daily-stats (date-key uint) (data-mb uint) (revenue uint))
  (let (
    (current-stats (map-get? daily-platform-stats { date-key: date-key }))
    (daily-sessions (+ (default-to u0 (get daily-sessions current-stats)) u1))
    (daily-data (+ (default-to u0 (get daily-data-mb current-stats)) data-mb))
    (daily-rev (+ (default-to u0 (get daily-revenue current-stats)) revenue))
  )
    (map-set daily-platform-stats
      { date-key: date-key }
      {
        daily-sessions: daily-sessions,
        daily-data-mb: daily-data,
        daily-revenue: daily-rev,
        active-providers: (count-active-providers),
        active-users: (count-active-users date-key)
      }
    )
    (ok true)
  )
)

(define-private (calculate-uptime-percentage (provider principal))
  (let (
    (provider-info (map-get? providers { provider: provider }))
    (registration-block (default-to stacks-block-height (get registered-at provider-info)))
    (blocks-since-registration (- stacks-block-height registration-block))
    (analytics (map-get? provider-analytics { provider: provider }))
    (last-activity (default-to stacks-block-height (get last-activity-block analytics)))
    (blocks-inactive (- stacks-block-height last-activity))
  )
    (if (<= blocks-since-registration u0)
      u100
      (/ (* (- blocks-since-registration blocks-inactive) u100) blocks-since-registration)
    )
  )
)

(define-private (count-active-providers)
  (var-get total-providers)
)

(define-private (count-active-users (date-key uint))
  (var-get total-sessions)
)

(define-read-only (get-session-usage-data (session-id uint))
  (map-get? session-usage-data { session-id: session-id })
)

(define-read-only (get-provider-analytics (provider principal))
  (map-get? provider-analytics { provider: provider })
)

(define-read-only (get-user-analytics (user principal))
  (map-get? user-analytics { user: user })
)

(define-read-only (get-daily-platform-stats (date-key uint))
  (map-get? daily-platform-stats { date-key: date-key })
)

(define-read-only (get-bandwidth-quality-metrics (session-id uint))
  (map-get? bandwidth-quality-metrics { session-id: session-id })
)

(define-read-only (get-total-data-transferred)
  (var-get total-data-transferred)
)

(define-read-only (get-provider-efficiency-score (provider principal))
  (default-to u0 (get average-efficiency-score (map-get? provider-analytics { provider: provider })))
)

(define-read-only (get-user-usage-stats (user principal))
  (let (
    (analytics (map-get? user-analytics { user: user }))
    (total-data (default-to u0 (get total-data-consumed-mb analytics)))
    (user-total-sessions (default-to u0 (get total-sessions-used analytics)))
    (avg-cost (default-to u0 (get average-session-cost analytics)))
  )
    {
      total-data-mb: total-data,
      total-sessions: user-total-sessions,
      average-cost-per-session: avg-cost,
      data-per-session: (if (> user-total-sessions u0) (/ total-data user-total-sessions) u0)
    }
  )
)

(define-read-only (get-platform-efficiency-overview)
  (let (
    (total-data (var-get total-data-transferred))
    (platform-total-sessions (var-get total-sessions))
  )
    {
      total-data-transferred-mb: total-data,
      total-sessions: platform-total-sessions,
      average-data-per-session: (if (> platform-total-sessions u0) (/ total-data platform-total-sessions) u0),
      total-providers: (var-get total-providers)
    }
  )
)