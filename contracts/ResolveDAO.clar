(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_DISPUTE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_STAKE (err u104))
(define-constant ERR_VOTING_ENDED (err u105))
(define-constant ERR_VOTING_ACTIVE (err u106))
(define-constant ERR_NOT_PARTICIPANT (err u107))
(define-constant ERR_APPEAL_EXISTS (err u108))
(define-constant ERR_APPEAL_NOT_FOUND (err u109))
(define-constant ERR_APPEAL_DEADLINE_PASSED (err u110))
(define-constant ERR_INSUFFICIENT_TIER (err u111))
(define-constant ERR_APPEAL_RESOLVED (err u112))
(define-constant ERR_INVALID_APPEAL_PERIOD (err u113))
(define-constant ERR_PERFORMANCE_NOT_FOUND (err u114))
(define-constant ERR_INSUFFICIENT_PERFORMANCE (err u115))
(define-constant ERR_INVALID_PERIOD (err u116))
(define-constant ERR_MEDIATION_NOT_FOUND (err u117))
(define-constant ERR_MEDIATION_EXISTS (err u118))
(define-constant ERR_MEDIATION_ENDED (err u119))
(define-constant ERR_NOT_MEDIATOR (err u120))
(define-constant ERR_PARTIES_NOT_AGREED (err u121))

(define-constant MIN_ARBITRATOR_STAKE u1000000)
(define-constant DISPUTE_FEE u100000)
(define-constant VOTING_PERIOD u144)
(define-constant APPEAL_WINDOW u72)
(define-constant APPEAL_VOTING_PERIOD u96)
(define-constant TIER_ONE_MIN_STAKE u1000000)
(define-constant TIER_TWO_MIN_STAKE u5000000)
(define-constant TIER_THREE_MIN_STAKE u10000000)
(define-constant APPEAL_FEE_MULTIPLIER u2)
(define-constant PERFORMANCE_TRACKING_WINDOW u1000)
(define-constant MIN_PERFORMANCE_SCORE u7000)
(define-constant CONSENSUS_WEIGHT_MULTIPLIER u2)
(define-constant MEDIATION_FEE u50000)
(define-constant MEDIATION_PERIOD u48)

(define-data-var next-dispute-id uint u1)
(define-data-var total-arbitrators uint u0)
(define-data-var next-appeal-id uint u1)
(define-data-var next-mediation-id uint u1)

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
    joined-at: uint,
    arbitrator-tier: uint,
    last-vote-block: uint,
    fast-response-count: uint,
    consensus-votes: uint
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

(define-map appeals
  { appeal-id: uint }
  {
    dispute-id: uint,
    appellant: principal,
    reason: (string-ascii 300),
    appeal-fee: uint,
    appeal-tier: uint,
    status: (string-ascii 20),
    created-at: uint,
    voting-ends-at: uint,
    votes-for-original: uint,
    votes-for-appeal: uint,
    total-votes: uint,
    result: (optional (string-ascii 20))
  }
)

(define-map appeal-votes
  { appeal-id: uint, arbitrator: principal }
  {
    vote: (string-ascii 10),
    voted-at: uint,
    stake-weight: uint
  }
)

(define-map arbitrator-performance
  { arbitrator: principal }
  {
    accuracy-score: uint,
    response-time-score: uint,
    consensus-score: uint,
    overall-score: uint,
    performance-period: uint,
    disputes-in-period: uint,
    last-updated: uint
  }
)

(define-map performance-history
  { arbitrator: principal, period: uint }
  {
    period-start: uint,
    period-end: uint,
    votes-cast: uint,
    correct-decisions: uint,
    fast-responses: uint,
    consensus-alignments: uint,
    avg-response-time: uint,
    score-snapshot: uint
  }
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
        joined-at: stacks-block-height,
        arbitrator-tier: (get-arbitrator-tier stake-amount),
        last-vote-block: u0,
        fast-response-count: u0,
        consensus-votes: u0
      }
    )
    
    (map-set arbitrator-performance
      { arbitrator: tx-sender }
      {
        accuracy-score: u5000,
        response-time-score: u5000,
        consensus-score: u5000,
        overall-score: u5000,
        performance-period: u0,
        disputes-in-period: u0,
        last-updated: stacks-block-height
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
      
      (let (
        (response-time (- stacks-block-height (get created-at dispute)))
        (is-fast-response (<= response-time u24))
      )
        (map-set arbitrators
          { arbitrator: tx-sender }
          (merge arbitrator-data {
            total-votes: (+ (get total-votes arbitrator-data) u1),
            last-vote-block: stacks-block-height,
            fast-response-count: (if is-fast-response 
              (+ (get fast-response-count arbitrator-data) u1)
              (get fast-response-count arbitrator-data)
            )
          })
        )
        (try! (update-arbitrator-performance tx-sender dispute-id))
        (ok true)
      )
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

(define-public (update-arbitrator-performance (arbitrator principal) (dispute-id uint))
  (let (
    (performance-data (default-to 
      { 
        accuracy-score: u5000, 
        response-time-score: u5000, 
        consensus-score: u5000, 
        overall-score: u5000, 
        performance-period: u0, 
        disputes-in-period: u0, 
        last-updated: stacks-block-height 
      } 
      (map-get? arbitrator-performance { arbitrator: arbitrator })
    ))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: arbitrator }) ERR_NOT_AUTHORIZED))
    (current-period (/ stacks-block-height PERFORMANCE_TRACKING_WINDOW))
  )
    (let (
      (accuracy-score (calculate-accuracy-score arbitrator))
      (response-score (calculate-response-time-score arbitrator))
      (consensus-score (calculate-consensus-score arbitrator))
    )
      (let (
        (new-overall-score (/ (+ (+ accuracy-score response-score) consensus-score) u3))
      )
        (map-set arbitrator-performance
          { arbitrator: arbitrator }
          {
            accuracy-score: accuracy-score,
            response-time-score: response-score,
            consensus-score: consensus-score,
            overall-score: new-overall-score,
            performance-period: current-period,
            disputes-in-period: (+ (get disputes-in-period performance-data) u1),
            last-updated: stacks-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-private (calculate-accuracy-score (arbitrator principal))
  (let (
    (arbitrator-data (unwrap-panic (map-get? arbitrators { arbitrator: arbitrator })))
    (total-votes (get total-votes arbitrator-data))
    (correct-votes (get correct-votes arbitrator-data))
  )
    (if (> total-votes u0)
      (let ((score (* (/ (* correct-votes u10000) total-votes) u1)))
        (if (> score u10000) u10000 score)
      )
      u5000
    )
  )
)

(define-private (calculate-response-time-score (arbitrator principal))
  (let (
    (arbitrator-data (unwrap-panic (map-get? arbitrators { arbitrator: arbitrator })))
    (total-votes (get total-votes arbitrator-data))
    (fast-responses (get fast-response-count arbitrator-data))
  )
    (if (> total-votes u0)
      (let ((score (* (/ (* fast-responses u10000) total-votes) u1)))
        (if (> score u10000) u10000 score)
      )
      u5000
    )
  )
)

(define-private (calculate-consensus-score (arbitrator principal))
  (let (
    (arbitrator-data (unwrap-panic (map-get? arbitrators { arbitrator: arbitrator })))
    (total-votes (get total-votes arbitrator-data))
    (consensus-votes (get consensus-votes arbitrator-data))
  )
    (if (> total-votes u0)
      (let ((score (* (/ (* consensus-votes u10000) total-votes) u1)))
        (if (> score u10000) u10000 score)
      )
      u5000
    )
  )
)

(define-public (update-arbitrator-reputation-after-dispute (dispute-id uint))
  (let (
    (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
    (winning-side (get winner dispute))
  )
    (match winning-side
      winner (let (
        (plaintiff-vote-count (get votes-for-plaintiff dispute))
        (defendant-vote-count (get votes-for-defendant dispute))
        (winning-vote-count (if (is-eq winner (get plaintiff dispute)) plaintiff-vote-count defendant-vote-count))
        (total-vote-count (+ plaintiff-vote-count defendant-vote-count))
      )
        (update-all-arbitrator-reputation dispute-id winner winning-vote-count total-vote-count)
      )
      (ok false)
    )
  )
)

(define-private (update-all-arbitrator-reputation (dispute-id uint) (winner principal) (winning-votes uint) (total-votes uint))
  (ok true)
)

(define-public (qualify-arbitrator-by-performance (arbitrator principal) (required-tier uint))
  (let (
    (performance-data (unwrap! (map-get? arbitrator-performance { arbitrator: arbitrator }) ERR_PERFORMANCE_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: arbitrator }) ERR_NOT_AUTHORIZED))
    (overall-score (get overall-score performance-data))
  )
    (asserts! (get is-active arbitrator-data) ERR_NOT_AUTHORIZED)
    (asserts! (>= overall-score MIN_PERFORMANCE_SCORE) ERR_INSUFFICIENT_PERFORMANCE)
    (asserts! (>= (get arbitrator-tier arbitrator-data) required-tier) ERR_INSUFFICIENT_TIER)
    (ok true)
  )
)

(define-public (create-performance-snapshot (arbitrator principal))
  (let (
    (performance-data (unwrap! (map-get? arbitrator-performance { arbitrator: arbitrator }) ERR_PERFORMANCE_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: arbitrator }) ERR_NOT_AUTHORIZED))
    (current-period (/ stacks-block-height PERFORMANCE_TRACKING_WINDOW))
  )
    (map-set performance-history
      { arbitrator: arbitrator, period: current-period }
      {
        period-start: (* current-period PERFORMANCE_TRACKING_WINDOW),
        period-end: (+ (* current-period PERFORMANCE_TRACKING_WINDOW) PERFORMANCE_TRACKING_WINDOW),
        votes-cast: (get total-votes arbitrator-data),
        correct-decisions: (get correct-votes arbitrator-data),
        fast-responses: (get fast-response-count arbitrator-data),
        consensus-alignments: (get consensus-votes arbitrator-data),
        avg-response-time: (if (> (get total-votes arbitrator-data) u0) 
          (/ u24 u2) 
          u0
        ),
        score-snapshot: (get overall-score performance-data)
      }
    )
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

(define-private (get-arbitrator-tier (stake-amount uint))
  (if (>= stake-amount TIER_THREE_MIN_STAKE)
    u3
    (if (>= stake-amount TIER_TWO_MIN_STAKE)
      u2
      u1
    )
  )
)

(define-public (file-appeal 
  (dispute-id uint)
  (reason (string-ascii 300))
  (appeal-tier uint)
)
  (let (
    (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
    (appeal-id (var-get next-appeal-id))
    (appellant-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    (base-fee (get stake-amount dispute))
    (appeal-fee (* base-fee APPEAL_FEE_MULTIPLIER))
    (deadline (+ (get voting-ends-at dispute) APPEAL_WINDOW))
  )
    (asserts! (is-eq (get status dispute) "resolved") ERR_INVALID_STATUS)
    (asserts! (is-none (map-get? appeals { appeal-id: appeal-id })) ERR_APPEAL_EXISTS)
    (asserts! (<= stacks-block-height deadline) ERR_APPEAL_DEADLINE_PASSED)
    (asserts! (>= appellant-balance appeal-fee) ERR_INSUFFICIENT_STAKE)
    (asserts! (and (>= appeal-tier u1) (<= appeal-tier u3)) ERR_INSUFFICIENT_TIER)
    
    (match (get winner dispute)
      winning-party (asserts! (not (is-eq winning-party tx-sender)) ERR_NOT_AUTHORIZED)
      true
    )
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (- appellant-balance appeal-fee) }
    )
    
    (map-set appeals
      { appeal-id: appeal-id }
      {
        dispute-id: dispute-id,
        appellant: tx-sender,
        reason: reason,
        appeal-fee: appeal-fee,
        appeal-tier: appeal-tier,
        status: "active",
        created-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height APPEAL_VOTING_PERIOD),
        votes-for-original: u0,
        votes-for-appeal: u0,
        total-votes: u0,
        result: none
      }
    )
    
    (var-set next-appeal-id (+ appeal-id u1))
    (ok appeal-id)
  )
)

(define-public (vote-on-appeal (appeal-id uint) (support-appeal bool))
  (let (
    (appeal (unwrap! (map-get? appeals { appeal-id: appeal-id }) ERR_APPEAL_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: tx-sender }) ERR_NOT_AUTHORIZED))
    (existing-vote (map-get? appeal-votes { appeal-id: appeal-id, arbitrator: tx-sender }))
    (required-tier (get appeal-tier appeal))
    (arbitrator-tier (get arbitrator-tier arbitrator-data))
  )
    (asserts! (is-eq (get status appeal) "active") ERR_INVALID_STATUS)
    (asserts! (<= stacks-block-height (get voting-ends-at appeal)) ERR_VOTING_ENDED)
    (asserts! (get is-active arbitrator-data) ERR_NOT_AUTHORIZED)
    (asserts! (>= arbitrator-tier required-tier) ERR_INSUFFICIENT_TIER)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    (let (
      (stake-weight (get stake-amount arbitrator-data))
      (new-votes-original (if support-appeal
        (get votes-for-original appeal)
        (+ (get votes-for-original appeal) stake-weight)
      ))
      (new-votes-appeal (if support-appeal
        (+ (get votes-for-appeal appeal) stake-weight)
        (get votes-for-appeal appeal)
      ))
    )
      (map-set appeal-votes
        { appeal-id: appeal-id, arbitrator: tx-sender }
        {
          vote: (if support-appeal "appeal" "original"),
          voted-at: stacks-block-height,
          stake-weight: stake-weight
        }
      )
      
      (map-set appeals
        { appeal-id: appeal-id }
        (merge appeal {
          votes-for-original: new-votes-original,
          votes-for-appeal: new-votes-appeal,
          total-votes: (+ (get total-votes appeal) u1)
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

(define-public (finalize-appeal (appeal-id uint))
  (let (
    (appeal (unwrap! (map-get? appeals { appeal-id: appeal-id }) ERR_APPEAL_NOT_FOUND))
    (dispute (unwrap! (map-get? disputes { dispute-id: (get dispute-id appeal) }) ERR_DISPUTE_NOT_FOUND))
  )
    (asserts! (is-eq (get status appeal) "active") ERR_INVALID_STATUS)
    (asserts! (> stacks-block-height (get voting-ends-at appeal)) ERR_VOTING_ACTIVE)
    
    (let (
      (appeal-successful (> (get votes-for-appeal appeal) (get votes-for-original appeal)))
      (appeal-fee (get appeal-fee appeal))
      (appellant (get appellant appeal))
      (original-winner (get winner dispute))
    )
      (map-set appeals
        { appeal-id: appeal-id }
        (merge appeal {
          status: "resolved",
          result: (some (if appeal-successful "appeal-won" "appeal-lost"))
        })
      )
      
      (if appeal-successful
        (begin
          (match original-winner
            previous-winner (begin
              (let (
                (stake-amount (get stake-amount dispute))
                (appellant-balance (default-to u0 (get balance (map-get? user-balances { user: appellant }))))
                (previous-winner-balance (default-to u0 (get balance (map-get? user-balances { user: previous-winner }))))
              )
                (map-set user-balances
                  { user: appellant }
                  { balance: (+ (+ appellant-balance stake-amount) appeal-fee) }
                )
                (map-set user-balances
                  { user: previous-winner }
                  { balance: (- previous-winner-balance stake-amount) }
                )
                (map-set disputes
                  { dispute-id: (get dispute-id appeal) }
                  (merge dispute {
                    winner: (some appellant),
                    status: "appealed"
                  })
                )
              )
            )
            (begin
              (let (
                (appellant-balance (default-to u0 (get balance (map-get? user-balances { user: appellant }))))
              )
                (map-set user-balances
                  { user: appellant }
                  { balance: (+ appellant-balance appeal-fee) }
                )
                (map-set disputes
                  { dispute-id: (get dispute-id appeal) }
                  (merge dispute {
                    winner: (some appellant),
                    status: "appealed"
                  })
                )
              )
            )
          )
        )
        false
      )
      
      (ok appeal-successful)
    )
  )
)

(define-read-only (get-appeal (appeal-id uint))
  (map-get? appeals { appeal-id: appeal-id })
)

(define-read-only (get-appeal-vote (appeal-id uint) (arbitrator principal))
  (map-get? appeal-votes { appeal-id: appeal-id, arbitrator: arbitrator })
)

(define-read-only (get-next-appeal-id)
  (var-get next-appeal-id)
)

(define-read-only (can-appeal-dispute (dispute-id uint))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute (let (
      (deadline (+ (get voting-ends-at dispute) APPEAL_WINDOW))
    )
      (and 
        (is-eq (get status dispute) "resolved")
        (<= stacks-block-height deadline)
      )
    )
    false
  )
)

(define-read-only (get-arbitrator-performance (arbitrator principal))
  (map-get? arbitrator-performance { arbitrator: arbitrator })
)

(define-read-only (get-performance-history (arbitrator principal) (period uint))
  (map-get? performance-history { arbitrator: arbitrator, period: period })
)

(define-read-only (get-arbitrator-ranking (arbitrator principal))
  (match (map-get? arbitrator-performance { arbitrator: arbitrator })
    performance (let (
      (overall-score (get overall-score performance))
    )
      (if (>= overall-score u9000)
        "excellent"
        (if (>= overall-score u7500)
          "good"
          (if (>= overall-score u5000)
            "average"
            "poor"
          )
        )
      )
    )
    "unranked"
  )
)

(define-read-only (is-qualified-arbitrator (arbitrator principal) (required-tier uint))
  (match (map-get? arbitrator-performance { arbitrator: arbitrator })
    performance (match (map-get? arbitrators { arbitrator: arbitrator })
      arbitrator-data (and
        (get is-active arbitrator-data)
        (>= (get overall-score performance) MIN_PERFORMANCE_SCORE)
        (>= (get arbitrator-tier arbitrator-data) required-tier)
      )
      false
    )
    false
  )
)

(define-read-only (get-current-performance-period)
  (/ stacks-block-height PERFORMANCE_TRACKING_WINDOW)
)

;; Mediation System Maps
(define-map mediation-sessions
  { mediation-id: uint }
  {
    plaintiff: principal,
    defendant: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    mediator: (optional principal),
    status: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    plaintiff-agreed: bool,
    defendant-agreed: bool,
    resolution: (optional (string-ascii 300))
  }
)

(define-map mediator-stats
  { mediator: principal }
  {
    total-mediations: uint,
    successful-mediations: uint,
    avg-resolution-time: uint,
    specialization: (string-ascii 50)
  }
)

;; Mediation System Functions
(define-public (request-mediation
  (defendant principal)
  (title (string-ascii 100))
  (description (string-ascii 500))
)
  (let (
    (mediation-id (var-get next-mediation-id))
    (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
  )
    (asserts! (>= current-balance MEDIATION_FEE) ERR_INSUFFICIENT_STAKE)
    (asserts! (not (is-eq tx-sender defendant)) ERR_NOT_AUTHORIZED)
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance MEDIATION_FEE) }
    )
    
    (map-set mediation-sessions
      { mediation-id: mediation-id }
      {
        plaintiff: tx-sender,
        defendant: defendant,
        title: title,
        description: description,
        mediator: none,
        status: "pending",
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height MEDIATION_PERIOD),
        plaintiff-agreed: true,
        defendant-agreed: false,
        resolution: none
      }
    )
    
    (var-set next-mediation-id (+ mediation-id u1))
    (ok mediation-id)
  )
)

(define-public (accept-mediation (mediation-id uint))
  (let (
    (mediation (unwrap! (map-get? mediation-sessions { mediation-id: mediation-id }) ERR_MEDIATION_NOT_FOUND))
  )
    (asserts! (is-eq (get defendant mediation) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status mediation) "pending") ERR_INVALID_STATUS)
    (asserts! (<= stacks-block-height (get expires-at mediation)) ERR_MEDIATION_ENDED)
    
    (map-set mediation-sessions
      { mediation-id: mediation-id }
      (merge mediation {
        defendant-agreed: true,
        status: "accepted"
      })
    )
    (ok true)
  )
)

(define-public (assign-mediator (mediation-id uint))
  (let (
    (mediation (unwrap! (map-get? mediation-sessions { mediation-id: mediation-id }) ERR_MEDIATION_NOT_FOUND))
    (arbitrator-data (unwrap! (map-get? arbitrators { arbitrator: tx-sender }) ERR_NOT_AUTHORIZED))
  )
    (asserts! (is-eq (get status mediation) "accepted") ERR_INVALID_STATUS)
    (asserts! (get is-active arbitrator-data) ERR_NOT_AUTHORIZED)
    (asserts! (>= (get arbitrator-tier arbitrator-data) u1) ERR_INSUFFICIENT_TIER)
    (asserts! (<= stacks-block-height (get expires-at mediation)) ERR_MEDIATION_ENDED)
    (asserts! (is-none (get mediator mediation)) ERR_NOT_AUTHORIZED)
    
    (map-set mediation-sessions
      { mediation-id: mediation-id }
      (merge mediation {
        mediator: (some tx-sender),
        status: "active"
      })
    )
    
    ;; Initialize mediator stats if not exist
    (let (
      (existing-stats (map-get? mediator-stats { mediator: tx-sender }))
    )
      (if (is-none existing-stats)
        (map-set mediator-stats
          { mediator: tx-sender }
          {
            total-mediations: u1,
            successful-mediations: u0,
            avg-resolution-time: u0,
            specialization: "general"
          }
        )
        (map-set mediator-stats
          { mediator: tx-sender }
          (merge (unwrap-panic existing-stats) {
            total-mediations: (+ (get total-mediations (unwrap-panic existing-stats)) u1)
          })
        )
      )
    )
    (ok true)
  )
)

(define-public (conclude-mediation (mediation-id uint) (resolution (string-ascii 300)) (successful bool))
  (let (
    (mediation (unwrap! (map-get? mediation-sessions { mediation-id: mediation-id }) ERR_MEDIATION_NOT_FOUND))
    (mediator-principal (unwrap! (get mediator mediation) ERR_NOT_MEDIATOR))
  )
    (asserts! (is-eq mediator-principal tx-sender) ERR_NOT_MEDIATOR)
    (asserts! (is-eq (get status mediation) "active") ERR_INVALID_STATUS)
    (asserts! (<= stacks-block-height (get expires-at mediation)) ERR_MEDIATION_ENDED)
    
    (let (
      (resolution-time (- stacks-block-height (get created-at mediation)))
      (mediation-fee MEDIATION_FEE)
      (mediator-payment (/ mediation-fee u2))
      (refund-amount (/ mediation-fee u2))
    )
      (map-set mediation-sessions
        { mediation-id: mediation-id }
        (merge mediation {
          status: (if successful "resolved" "failed"),
          resolution: (some resolution)
        })
      )
      
      ;; Pay mediator
      (let (
        (mediator-balance (default-to u0 (get balance (map-get? user-balances { user: mediator-principal }))))
      )
        (map-set user-balances
          { user: mediator-principal }
          { balance: (+ mediator-balance mediator-payment) }
        )
      )
      
      ;; Refund partial fee to plaintiff
      (let (
        (plaintiff-balance (default-to u0 (get balance (map-get? user-balances { user: (get plaintiff mediation) }))))
      )
        (map-set user-balances
          { user: (get plaintiff mediation) }
          { balance: (+ plaintiff-balance refund-amount) }
        )
      )
      
      ;; Update mediator stats
      (let (
        (current-stats (unwrap-panic (map-get? mediator-stats { mediator: mediator-principal })))
      )
        (map-set mediator-stats
          { mediator: mediator-principal }
          (merge current-stats {
            successful-mediations: (if successful 
              (+ (get successful-mediations current-stats) u1)
              (get successful-mediations current-stats)
            ),
            avg-resolution-time: (/ (+ (get avg-resolution-time current-stats) resolution-time) u2)
          })
        )
      )
      
      (ok successful)
    )
  )
)

;; Read-only functions for mediation
(define-read-only (get-mediation (mediation-id uint))
  (map-get? mediation-sessions { mediation-id: mediation-id })
)

(define-read-only (get-mediator-stats (mediator principal))
  (map-get? mediator-stats { mediator: mediator })
)

(define-read-only (get-next-mediation-id)
  (var-get next-mediation-id)
)

(define-read-only (can-mediate (arbitrator principal))
  (match (map-get? arbitrators { arbitrator: arbitrator })
    arbitrator-data (and
      (get is-active arbitrator-data)
      (>= (get arbitrator-tier arbitrator-data) u1)
      (>= (get overall-score 
        (default-to { overall-score: u5000 } 
          (map-get? arbitrator-performance { arbitrator: arbitrator })
        )
      ) u5000)
    )
    false
  )
)

