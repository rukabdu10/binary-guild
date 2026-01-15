;; Binary Guild - Decentralized Gaming Guild Management System
;; A cross-chain gaming ecosystem with algorithmic reputation and dynamic rewards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))

;; Data Variables
(define-data-var guild-count uint u0)
(define-data-var total-governance-tokens uint u0)

;; Data Maps
(define-map guilds
  { guild-id: uint }
  {
    name: (string-ascii 50),
    leader: principal,
    treasury-balance: uint,
    member-count: uint,
    reputation-score: uint,
    territory-count: uint,
    created-at: uint
  }
)

(define-map guild-members
  { guild-id: uint, member: principal }
  {
    reputation: uint,
    governance-tokens: uint,
    quests-completed: uint,
    strategic-votes: uint,
    correct-predictions: uint,
    joined-at: uint,
    is-active: bool
  }
)

(define-map member-guilds
  { member: principal }
  { guild-id: uint }
)

(define-map quest-rewards
  { guild-id: uint, quest-id: uint }
  {
    reward-amount: uint,
    completed: bool,
    completed-by: (optional principal),
    difficulty: uint
  }
)

(define-map governance-proposals
  { guild-id: uint, proposal-id: uint }
  {
    proposer: principal,
    description: (string-ascii 256),
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    created-at: uint
  }
)

;; Private Functions
(define-private (calculate-reputation-bonus (quests uint) (votes uint) (predictions uint))
  (+ 
    (* quests u10)
    (* votes u5)
    (* predictions u15)
  )
)

;; Public Functions

;; Create a new guild
(define-public (create-guild (name (string-ascii 50)))
  (let
    (
      (new-guild-id (+ (var-get guild-count) u1))
    )
    (asserts! (is-none (map-get? member-guilds { member: tx-sender })) err-already-exists)
    
    (map-set guilds
      { guild-id: new-guild-id }
      {
        name: name,
        leader: tx-sender,
        treasury-balance: u0,
        member-count: u1,
        reputation-score: u100,
        territory-count: u0,
        created-at: block-height
      }
    )
    
    (map-set guild-members
      { guild-id: new-guild-id, member: tx-sender }
      {
        reputation: u100,
        governance-tokens: u1000,
        quests-completed: u0,
        strategic-votes: u0,
        correct-predictions: u0,
        joined-at: block-height,
        is-active: true
      }
    )
    
    (map-set member-guilds
      { member: tx-sender }
      { guild-id: new-guild-id }
    )
    
    (var-set guild-count new-guild-id)
    (var-set total-governance-tokens (+ (var-get total-governance-tokens) u1000))
    (ok new-guild-id)
  )
)

;; Join an existing guild
(define-public (join-guild (guild-id uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) err-not-found))
    )
    (asserts! (is-none (map-get? member-guilds { member: tx-sender })) err-already-exists)
    
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      {
        reputation: u50,
        governance-tokens: u100,
        quests-completed: u0,
        strategic-votes: u0,
        correct-predictions: u0,
        joined-at: block-height,
        is-active: true
      }
    )
    
    (map-set member-guilds
      { member: tx-sender }
      { guild-id: guild-id }
    )
    
    (map-set guilds
      { guild-id: guild-id }
      (merge guild { member-count: (+ (get member-count guild) u1) })
    )
    
    (var-set total-governance-tokens (+ (var-get total-governance-tokens) u100))
    (ok true)
  )
)

;; Complete a quest and earn rewards
(define-public (complete-quest (guild-id uint) (quest-id uint) (reward-amount uint))
  (let
    (
      (member-data (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) err-not-found))
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) err-not-found))
      (new-quests (+ (get quests-completed member-data) u1))
      (reputation-bonus (calculate-reputation-bonus u1 u0 u0))
      (new-reputation (+ (get reputation member-data) reputation-bonus))
      (token-reward (/ (* reward-amount new-reputation) u100))
    )
    
    (map-set quest-rewards
      { guild-id: guild-id, quest-id: quest-id }
      {
        reward-amount: reward-amount,
        completed: true,
        completed-by: (some tx-sender),
        difficulty: u1
      }
    )
    
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      (merge member-data {
        quests-completed: new-quests,
        reputation: new-reputation,
        governance-tokens: (+ (get governance-tokens member-data) token-reward)
      })
    )
    
    (map-set guilds
      { guild-id: guild-id }
      (merge guild {
        reputation-score: (+ (get reputation-score guild) reputation-bonus)
      })
    )
    
    (var-set total-governance-tokens (+ (var-get total-governance-tokens) token-reward))
    (ok token-reward)
  )
)

;; Submit a strategic prediction/vote
(define-public (submit-strategic-vote (guild-id uint) (proposal-id uint) (vote-for bool))
  (let
    (
      (member-data (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) err-not-found))
      (proposal (unwrap! (map-get? governance-proposals { guild-id: guild-id, proposal-id: proposal-id }) err-not-found))
      (new-votes (+ (get strategic-votes member-data) u1))
    )
    
    (map-set governance-proposals
      { guild-id: guild-id, proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) u1) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) u1))
      })
    )
    
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      (merge member-data { strategic-votes: new-votes })
    )
    
    (ok true)
  )
)

;; Record successful prediction for reputation boost
(define-public (record-successful-prediction (guild-id uint))
  (let
    (
      (member-data (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) err-not-found))
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) err-not-found))
      (new-predictions (+ (get correct-predictions member-data) u1))
      (reputation-bonus (calculate-reputation-bonus u0 u0 u1))
      (new-reputation (+ (get reputation member-data) reputation-bonus))
      (token-reward u50)
    )
    (asserts! (is-eq (get leader guild) tx-sender) err-unauthorized)
    
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      (merge member-data {
        correct-predictions: new-predictions,
        reputation: new-reputation,
        governance-tokens: (+ (get governance-tokens member-data) token-reward)
      })
    )
    
    (var-set total-governance-tokens (+ (var-get total-governance-tokens) token-reward))
    (ok token-reward)
  )
)

;; Contribute to guild treasury
(define-public (contribute-to-treasury (guild-id uint) (amount uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) err-not-found))
    )
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set guilds
      { guild-id: guild-id }
      (merge guild {
        treasury-balance: (+ (get treasury-balance guild) amount)
      })
    )
    
    (ok true)
  )
)

;; Expand territory (requires guild leader)
(define-public (expand-territory (guild-id uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) err-not-found))
      (cost (* (+ (get territory-count guild) u1) u1000))
    )
    (asserts! (is-eq (get leader guild) tx-sender) err-unauthorized)
    (asserts! (>= (get treasury-balance guild) cost) err-insufficient-balance)
    
    (map-set guilds
      { guild-id: guild-id }
      (merge guild {
        territory-count: (+ (get territory-count guild) u1),
        treasury-balance: (- (get treasury-balance guild) cost)
      })
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-guild-info (guild-id uint))
  (map-get? guilds { guild-id: guild-id })
)

(define-read-only (get-member-info (guild-id uint) (member principal))
  (map-get? guild-members { guild-id: guild-id, member: member })
)

(define-read-only (get-member-guild (member principal))
  (map-get? member-guilds { member: member })
)

(define-read-only (get-total-guilds)
  (ok (var-get guild-count))
)

(define-read-only (get-total-governance-tokens)
  (ok (var-get total-governance-tokens))
)

(define-read-only (get-proposal (guild-id uint) (proposal-id uint))
  (map-get? governance-proposals { guild-id: guild-id, proposal-id: proposal-id })
)