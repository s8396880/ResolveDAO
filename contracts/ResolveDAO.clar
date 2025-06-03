(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_DISPUTE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_STAKE (err u104))
(define-constant ERR_VOTING_ENDED (err u105))
(define-constant ERR_VOTING_ACTIVE (err u106))
(define-constant ERR_NOT_PARTICIPANT (err u107))

(define-constant MIN_ARBITRATOR_STAKE u1000000)
(define-constant DISPUTE_FEE u100000)
(define-constant VOTING_PERIOD u144)

(define-data-var next-dispute-id uint u1)
(define-data-var total-arbitrators uint u0)

(define-map disputes
  { dispute-id: uint }
  {
    plaintiff: principal,
    defendant: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    evidence-hash: (string-ascii 64),
    status: (string-ascii 20),
    created-at: uint,
    voting-ends-at: uint,
    votes-for-plaintiff: uint,
    votes-for-defendant: uint,
    total-votes: uint,
    winner: (optional principal),
    stake-amount: uint
  }
)

(define-map arbitrators
  { arbitrator: principal }
  {
    stake-amount: uint,
    reputation: uint,
    total-votes: uint,
    correct-votes: uint,
    is-active: bool,
    joined-at: uint
  }
)

(define-map dispute-votes
  { dispute-id: uint, arbitrator: principal }
  {
    vote: (string-ascii 10),
    voted-at: uint,
    stake-weight: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-public (register-arbitrator (stake-amount uint))
  (let (
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
  )
    (asserts! (>= stake-amount MIN_ARBITRATOR_STAKE) ERR_INSUFFICIENT_STAKE)
    (asserts! (>= current-balance stake-amount) ERR_INSUFFICIENT_STAKE)
    
    (map-set user-balances 
      { user: tx-sender }
      { balance: (- current-balance stake-amount) }
    )
    
    (map-set arbitrators
      { arbitrator: tx-sender }
      {
        stake-amount: stake-amount,
        reputation: u100,
        total-votes: u0,
        correct-votes: u0,
        is-active: true,
        joined-at: stacks-block-height
      }
    )
    
    (var-set total-arbitrators (+ (var-get total-arbitrators) u1))
    (ok true)
  )
)

(define-public (deposit (amount uint))
  (let (
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
  )
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

(define-public (create-dispute 
  (defendant principal)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (evidence-hash (string-ascii 64))
  (stake-amount uint)
)
  (let (
    (dispute-id (var-get next-dispute-id))
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    (total-cost (+ DISPUTE_FEE stake-amount))
  )
    (asserts! (>= current-balance total-cost) ERR_INSUFFICIENT_STAKE)
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance total-cost) }
    )
    
    (map-set disputes
      { dispute-id: dispute-id }
      {
        plaintiff: tx-sender,
        defendant: defendant,
        title: title,
        description: description,
        evidence-hash: evidence-hash,
        status: "active",
        created-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height VOTING_PERIOD),
        votes-for-plaintiff: u0,
        votes-for-defendant: u0,
        total-votes: u0,
        winner: none,
        stake-amount: stake-amount
      }
    )
    
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

(define-public (vote-on-dispute (dispute-id uint) (vote-for-plaintiff bool))
  (let (
    (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: tx-sender }) ERR_NOT_AUTHORIZED))
    (existing-vote (map-get? dispute-votes { dispute-id: dispute-id, arbitrator: tx-sender }))
  )
    (asserts! (is-eq (get status dispute) "active") ERR_INVALID_STATUS)
    (asserts! (<= stacks-block-height (get voting-ends-at dispute)) ERR_VOTING_ENDED)
    (asserts! (get is-active arbitrator-data) ERR_NOT_AUTHORIZED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    (let (
      (stake-weight (get stake-amount arbitrator-data))
      (new-votes-plaintiff (if vote-for-plaintiff 
        (+ (get votes-for-plaintiff dispute) stake-weight)
        (get votes-for-plaintiff dispute)
      ))
      (new-votes-defendant (if vote-for-plaintiff
        (get votes-for-defendant dispute)
        (+ (get votes-for-defendant dispute) stake-weight)
      ))
    )
      (map-set dispute-votes
        { dispute-id: dispute-id, arbitrator: tx-sender }
        {
          vote: (if vote-for-plaintiff "plaintiff" "defendant"),
          voted-at: stacks-block-height,
          stake-weight: stake-weight
        }
      )
      
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute {
          votes-for-plaintiff: new-votes-plaintiff,
          votes-for-defendant: new-votes-defendant,
          total-votes: (+ (get total-votes dispute) u1)
        })
      )
      
      (map-set arbitrators
        { arbitrator: tx-sender }
        (merge arbitrator-data {
          total-votes: (+ (get total-votes arbitrator-data) u1)
        })
      )
      
      (ok true)
    )
  )
)

(define-public (finalize-dispute (dispute-id uint))
  (let (
    (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
  )
    (asserts! (is-eq (get status dispute) "active") ERR_INVALID_STATUS)
    (asserts! (> stacks-block-height (get voting-ends-at dispute)) ERR_VOTING_ACTIVE)
    
    (let (
      (winner (if (> (get votes-for-plaintiff dispute) (get votes-for-defendant dispute))
        (some (get plaintiff dispute))
        (if (> (get votes-for-defendant dispute) (get votes-for-plaintiff dispute))
          (some (get defendant dispute))
          none
        )
      ))
      (stake-amount (get stake-amount dispute))
    )
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute {
          status: "resolved",
          winner: winner
        })
      )
      
      (match winner
        winning-party (begin
          (let (
            (current-balance (default-to u0 (get balance (map-get? user-balances { user: winning-party }))))
          )
            (map-set user-balances
              { user: winning-party }
              { balance: (+ current-balance stake-amount) }
            )
          )
        )
        (begin
          (let (
            (plaintiff-balance (default-to u0 (get balance (map-get? user-balances { user: (get plaintiff dispute) }))))
            (defendant-balance (default-to u0 (get balance (map-get? user-balances { user: (get defendant dispute) }))))
            (half-stake (/ stake-amount u2))
          )
            (map-set user-balances
              { user: (get plaintiff dispute) }
              { balance: (+ plaintiff-balance half-stake) }
            )
            (map-set user-balances
              { user: (get defendant dispute) }
              { balance: (+ defendant-balance half-stake) }
            )
          )
        )
      )
      
      (ok winner)
    )
  )
)

(define-public (withdraw-stake)
  (let (
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: tx-sender }) ERR_NOT_AUTHORIZED))
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
  )
    (asserts! (get is-active arbitrator-data) ERR_NOT_AUTHORIZED)
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance (get stake-amount arbitrator-data)) }
    )
    
    (map-set arbitrators
      { arbitrator: tx-sender }
      (merge arbitrator-data { is-active: false, stake-amount: u0 })
    )
    
    (var-set total-arbitrators (- (var-get total-arbitrators) u1))
    (ok true)
  )
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-arbitrator (arbitrator principal))
  (map-get? arbitrators { arbitrator: arbitrator })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-vote (dispute-id uint) (arbitrator principal))
  (map-get? dispute-votes { dispute-id: dispute-id, arbitrator: arbitrator })
)

(define-read-only (get-total-arbitrators)
  (var-get total-arbitrators)
)

(define-read-only (get-next-dispute-id)
  (var-get next-dispute-id)
)