;; biodiversity-funding-dao
;; Conservation funding allocation based on biodiversity indices and species threat assessments

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u301))
(define-constant ERR-INVALID-DATA (err u302))
(define-constant ERR-ALREADY-VOTED (err u303))
(define-constant ERR-VOTING-CLOSED (err u304))
(define-constant ERR-INSUFFICIENT-FUNDS (err u305))
(define-constant ERR-PROPOSAL-NOT-APPROVED (err u306))
(define-constant ERR-ALREADY-FUNDED (err u307))
(define-constant MIN-VOTING-POWER u100)
(define-constant VOTING-PERIOD u144000) ;; ~24 hours in blocks
(define-constant QUORUM-PERCENTAGE u30)
(define-constant APPROVAL-THRESHOLD u60)
(define-constant MAX-FUNDING-AMOUNT u1000000)
(define-constant BIODIVERSITY-BONUS u20)
(define-constant THREAT-LEVEL-MULTIPLIER u15)

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var total-proposals uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var total-members uint u0)
(define-data-var governance-token-supply uint u1000000)

;; Data Maps
;; DAO member registry with voting power
(define-map dao-members
  { member: principal }
  {
    voting-power: uint,
    reputation-score: uint,
    proposals-created: uint,
    votes-cast: uint,
    tokens-held: uint,
    member-since: uint,
    active-status: bool,
    specialization: (string-ascii 50)
  }
)

;; Conservation funding proposals
(define-map funding-proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    funding-amount: uint,
    project-location: { latitude: int, longitude: int },
    target-species: (list 5 (string-ascii 50)),
    biodiversity-impact: uint,
    threat-level-addressed: uint,
    conservation-method: (string-ascii 100),
    timeline-months: uint,
    expected-outcomes: (string-ascii 300),
    created-at: uint,
    voting-deadline: uint,
    approval-status: (string-ascii 20),
    funded: bool,
    funding-released: uint
  }
)

;; Voting records for proposals
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool,
    voting-power-used: uint,
    vote-timestamp: uint,
    justification: (string-ascii 200)
  }
)

;; Proposal voting statistics
(define-map voting-stats
  { proposal-id: uint }
  {
    total-votes-cast: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voting-power: uint,
    participation-rate: uint,
    final-result: (string-ascii 20)
  }
)

;; Biodiversity assessment data
(define-map biodiversity-assessments
  { assessment-id: uint }
  {
    proposal-id: uint,
    assessor: principal,
    species-count-impact: uint,
    habitat-restoration-area: uint,
    conservation-effectiveness: uint,
    threat-mitigation-score: uint,
    long-term-sustainability: uint,
    overall-biodiversity-score: uint,
    assessment-date: uint,
    verified: bool
  }
)

;; Conservation impact tracking
(define-map impact-tracking
  { proposal-id: uint }
  {
    funding-utilized: uint,
    species-populations-improved: (list 10 uint),
    habitat-area-restored: uint,
    conservation-milestones: (list 5 (string-ascii 100)),
    community-engagement-level: uint,
    scientific-publications: uint,
    measurable-outcomes: (string-ascii 400),
    final-impact-score: uint,
    project-completion-status: (string-ascii 30)
  }
)

;; Treasury and funding management
(define-map treasury-transactions
  { transaction-id: uint }
  {
    transaction-type: (string-ascii 20),
    amount: uint,
    recipient: (optional principal),
    proposal-id: (optional uint),
    description: (string-ascii 200),
    timestamp: uint,
    approved-by: principal
  }
)

;; Governance token balances
(define-map token-balances
  { holder: principal }
  {
    balance: uint,
    locked-tokens: uint,
    earned-rewards: uint,
    last-transaction: uint
  }
)

;; Private Functions

;; Calculate biodiversity impact score
(define-private (calculate-biodiversity-score (species-impact uint) (habitat-area uint) (threat-level uint))
  (let
    (
      (species-score (* species-impact u2))
      (habitat-score (/ habitat-area u100))
      (threat-bonus (* threat-level THREAT-LEVEL-MULTIPLIER))
      (total-score (+ (+ species-score habitat-score) threat-bonus))
    )
    (if (> total-score u100) u100 total-score)
  )
)

;; Check if member has sufficient voting power
(define-private (can-vote (voter principal) (required-power uint))
  (match (map-get? dao-members { member: voter })
    member-data (and 
                  (>= (get voting-power member-data) required-power)
                  (get active-status member-data))
    false
  )
)

;; Calculate funding priority score
(define-private (calculate-funding-priority (biodiversity-impact uint) (threat-level uint) (timeline uint))
  (let
    (
      (biodiversity-weight (* biodiversity-impact u3))
      (threat-weight (* threat-level u2))
      (urgency-bonus (if (<= timeline u12) u15 u0))
      (priority-score (+ (+ biodiversity-weight threat-weight) urgency-bonus))
    )
    (if (> priority-score u100) u100 priority-score)
  )
)

;; Update voting statistics
(define-private (update-voting-stats (proposal-id uint) (vote bool) (voting-power uint))
  (let
    (
      (existing-stats (default-to
        { total-votes-cast: u0, yes-votes: u0, no-votes: u0, total-voting-power: u0, participation-rate: u0, final-result: "PENDING" }
        (map-get? voting-stats { proposal-id: proposal-id })
      ))
      (new-total-votes (+ (get total-votes-cast existing-stats) u1))
      (new-yes-votes (+ (get yes-votes existing-stats) (if vote u1 u0)))
      (new-no-votes (+ (get no-votes existing-stats) (if vote u0 u1)))
      (new-voting-power (+ (get total-voting-power existing-stats) voting-power))
    )
    (map-set voting-stats
      { proposal-id: proposal-id }
      (merge existing-stats {
        total-votes-cast: new-total-votes,
        yes-votes: new-yes-votes,
        no-votes: new-no-votes,
        total-voting-power: new-voting-power
      })
    )
  )
)

;; Check if proposal meets approval criteria
(define-private (check-proposal-approval (proposal-id uint))
  (let
    (
      (stats (unwrap-panic (map-get? voting-stats { proposal-id: proposal-id })))
      (total-dao-members (var-get total-members))
      (participation-rate (/ (* (get total-votes-cast stats) u100) total-dao-members))
      (approval-rate (if (> (get total-votes-cast stats) u0) 
                       (/ (* (get yes-votes stats) u100) (get total-votes-cast stats)) u0))
    )
    (and 
      (>= participation-rate QUORUM-PERCENTAGE)
      (>= approval-rate APPROVAL-THRESHOLD)
    )
  )
)

;; Public Functions

;; Join DAO as a member
(define-public (join-dao (specialization (string-ascii 50)))
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (existing-member (map-get? dao-members { member: tx-sender }))
    )
    (asserts! (is-none existing-member) ERR-INVALID-DATA)
    
    (map-set dao-members
      { member: tx-sender }
      {
        voting-power: MIN-VOTING-POWER,
        reputation-score: u10,
        proposals-created: u0,
        votes-cast: u0,
        tokens-held: u1000,
        member-since: current-time,
        active-status: true,
        specialization: specialization
      }
    )
    
    ;; Grant initial tokens
    (map-set token-balances
      { holder: tx-sender }
      {
        balance: u1000,
        locked-tokens: u0,
        earned-rewards: u0,
        last-transaction: current-time
      }
    )
    
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; Submit conservation funding proposal
(define-public (submit-proposal (title (string-ascii 100)) (description (string-ascii 500))
                               (funding-amount uint) (latitude int) (longitude int)
                               (target-species (list 5 (string-ascii 50))) (biodiversity-impact uint)
                               (threat-level-addressed uint) (conservation-method (string-ascii 100))
                               (timeline-months uint) (expected-outcomes (string-ascii 300)))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (member-data (unwrap! (map-get? dao-members { member: tx-sender }) ERR-UNAUTHORIZED))
      (voting-deadline (+ current-time VOTING-PERIOD))
    )
    (asserts! (get active-status member-data) ERR-UNAUTHORIZED)
    (asserts! (> (len title) u0) ERR-INVALID-DATA)
    (asserts! (and (> funding-amount u0) (<= funding-amount MAX-FUNDING-AMOUNT)) ERR-INVALID-DATA)
    (asserts! (<= biodiversity-impact u100) ERR-INVALID-DATA)
    (asserts! (<= threat-level-addressed u5) ERR-INVALID-DATA)
    
    (map-set funding-proposals
      { proposal-id: proposal-id }
      {
        title: title,
        description: description,
        proposer: tx-sender,
        funding-amount: funding-amount,
        project-location: { latitude: latitude, longitude: longitude },
        target-species: target-species,
        biodiversity-impact: biodiversity-impact,
        threat-level-addressed: threat-level-addressed,
        conservation-method: conservation-method,
        timeline-months: timeline-months,
        expected-outcomes: expected-outcomes,
        created-at: current-time,
        voting-deadline: voting-deadline,
        approval-status: "PENDING",
        funded: false,
        funding-released: u0
      }
    )
    
    ;; Initialize voting stats
    (map-set voting-stats
      { proposal-id: proposal-id }
      {
        total-votes-cast: u0,
        yes-votes: u0,
        no-votes: u0,
        total-voting-power: u0,
        participation-rate: u0,
        final-result: "PENDING"
      }
    )
    
    ;; Update member stats
    (map-set dao-members
      { member: tx-sender }
      (merge member-data {
        proposals-created: (+ (get proposals-created member-data) u1),
        reputation-score: (+ (get reputation-score member-data) u5)
      })
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (var-set total-proposals (+ (var-get total-proposals) u1))
    (ok proposal-id)
  )
)

;; Vote on a funding proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool) (justification (string-ascii 200)))
  (let
    (
      (proposal (unwrap! (map-get? funding-proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (member-data (unwrap! (map-get? dao-members { member: tx-sender }) ERR-UNAUTHORIZED))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
    )
    (asserts! (can-vote tx-sender MIN-VOTING-POWER) ERR-UNAUTHORIZED)
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    (asserts! (< current-time (get voting-deadline proposal)) ERR-VOTING-CLOSED)
    
    ;; Record the vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: vote,
        voting-power-used: (get voting-power member-data),
        vote-timestamp: current-time,
        justification: justification
      }
    )
    
    ;; Update voting statistics
    (update-voting-stats proposal-id vote (get voting-power member-data))
    
    ;; Update member voting stats and reward
    (let
      (
        (new-votes-cast (+ (get votes-cast member-data) u1))
        (new-reputation (+ (get reputation-score member-data) u2))
        (token-reward u50)
      )
      (map-set dao-members
        { member: tx-sender }
        (merge member-data {
          votes-cast: new-votes-cast,
          reputation-score: new-reputation
        })
      )
      
      ;; Award voting tokens
      (let
        (
          (current-balance (default-to { balance: u0, locked-tokens: u0, earned-rewards: u0, last-transaction: current-time } 
                                       (map-get? token-balances { holder: tx-sender })))
          (new-balance (+ (get balance current-balance) token-reward))
        )
        (map-set token-balances
          { holder: tx-sender }
          (merge current-balance {
            balance: new-balance,
            earned-rewards: (+ (get earned-rewards current-balance) token-reward),
            last-transaction: current-time
          })
        )
      )
    )
    (ok true)
  )
)

;; Finalize proposal voting and determine approval
(define-public (finalize-proposal-voting (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? funding-proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (is-approved (check-proposal-approval proposal-id))
    )
    (asserts! (>= current-time (get voting-deadline proposal)) ERR-VOTING-CLOSED)
    (asserts! (is-eq (get approval-status proposal) "PENDING") ERR-INVALID-DATA)
    
    ;; Update proposal status
    (let
      (
        (new-status (if is-approved "APPROVED" "REJECTED"))
      )
      (map-set funding-proposals
        { proposal-id: proposal-id }
        (merge proposal { approval-status: new-status })
      )
      
      ;; Update voting stats with final result
      (let
        (
          (current-stats (unwrap-panic (map-get? voting-stats { proposal-id: proposal-id })))
        )
        (map-set voting-stats
          { proposal-id: proposal-id }
          (merge current-stats { final-result: new-status })
        )
      )
      
      (ok { approved: is-approved, status: new-status })
    )
  )
)

;; Release funding for approved proposals
(define-public (release-funding (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? funding-proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (current-treasury-balance (var-get treasury-balance))
    )
    (asserts! (is-eq (get approval-status proposal) "APPROVED") ERR-PROPOSAL-NOT-APPROVED)
    (asserts! (not (get funded proposal)) ERR-ALREADY-FUNDED)
    (asserts! (>= current-treasury-balance (get funding-amount proposal)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Transfer funds and update proposal
    (let
      (
        (funding-amount (get funding-amount proposal))
        (new-treasury-balance (- current-treasury-balance funding-amount))
      )
      (var-set treasury-balance new-treasury-balance)
      
      (map-set funding-proposals
        { proposal-id: proposal-id }
        (merge proposal {
          funded: true,
          funding-released: funding-amount
        })
      )
      
      ;; Initialize impact tracking
      (map-set impact-tracking
        { proposal-id: proposal-id }
        {
          funding-utilized: u0,
          species-populations-improved: (list),
          habitat-area-restored: u0,
          conservation-milestones: (list),
          community-engagement-level: u0,
          scientific-publications: u0,
          measurable-outcomes: "",
          final-impact-score: u0,
          project-completion-status: "IN_PROGRESS"
        }
      )
      
      (ok funding-amount)
    )
  )
)

;; Add funds to treasury (for simulation purposes)
(define-public (add-treasury-funds (amount uint))
  (begin
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok (var-get treasury-balance))
  )
)

;; Read-only functions for data retrieval

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? funding-proposals { proposal-id: proposal-id })
)

;; Get DAO member information
(define-read-only (get-member-info (member principal))
  (map-get? dao-members { member: member })
)

;; Get voting statistics
(define-read-only (get-voting-stats (proposal-id uint))
  (map-get? voting-stats { proposal-id: proposal-id })
)

;; Get vote details
(define-read-only (get-vote-details (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

;; Get biodiversity assessment
(define-read-only (get-biodiversity-assessment (assessment-id uint))
  (map-get? biodiversity-assessments { assessment-id: assessment-id })
)

;; Get impact tracking data
(define-read-only (get-impact-tracking (proposal-id uint))
  (map-get? impact-tracking { proposal-id: proposal-id })
)

;; Get token balance
(define-read-only (get-token-balance (holder principal))
  (map-get? token-balances { holder: holder })
)

;; Get treasury information
(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

;; Get total statistics
(define-read-only (get-dao-stats)
  {
    total-proposals: (var-get total-proposals),
    total-members: (var-get total-members),
    treasury-balance: (var-get treasury-balance),
    governance-token-supply: (var-get governance-token-supply)
  }
)

