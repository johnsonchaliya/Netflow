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

(define-data-var total-providers uint u0)
(define-data-var total-sessions uint u0)
(define-data-var platform-fee-rate uint u250)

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