;; LootShore Guild - Main Contract
;; Clarity Version: 2
;; Epoch: 2.1
;;
;; A blockchain gaming ecosystem with guild management, territory staking,
;; resource management, and governance via earned tokens.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-GUILD-NOT-FOUND (err u103))
(define-constant ERR-ISLAND-NOT-FOUND (err u104))
(define-constant ERR-INSUFFICIENT-TOKENS (err u105))
(define-constant ERR-ISLAND-ALREADY-LEASED (err u106))
(define-constant ERR-ISLAND-NOT-LEASED (err u107))
(define-constant ERR-INVALID-AMOUNT (err u108))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u109))
(define-constant ERR-ALREADY-VOTED (err u110))
(define-constant ERR-PROPOSAL-CLOSED (err u111))
(define-constant ERR-ISLAND-OWNED (err u112))

;; Collaboration reward multiplier (basis points, 10000 = 100%)
(define-constant BASE-REWARD u100)
(define-constant MAX-GUILD-MEMBERS u50)
(define-constant PROPOSAL-DURATION u1440) ;; ~10 days in blocks

;; ============================================================
;; FUNGIBLE TOKEN - Governance / Reward Token (LOOT)
;; ============================================================

(define-fungible-token loot-token)

;; ============================================================
;; NON-FUNGIBLE TOKEN - Island Territory
;; ============================================================

(define-non-fungible-token island-territory uint)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Guild registry
(define-map guilds
  { guild-id: uint }
  {
    name: (string-ascii 64),
    founder: principal,
    member-count: uint,
    total-contributions: uint,
    treasury: uint,        ;; LOOT tokens held by guild
    created-at: uint
  }
)

;; Guild membership
(define-map guild-members
  { guild-id: uint, member: principal }
  {
    joined-at: uint,
    contributions: uint,
    governance-weight: uint
  }
)

;; Island (territory) metadata
(define-map islands
  { island-id: uint }
  {
    guild-id: uint,
    name: (string-ascii 64),
    resource-level: uint,   ;; 1-100
    defense-rating: uint,   ;; 1-100
    is-leased: bool,
    lessee-guild: (optional uint),
    lease-rate: uint,       ;; LOOT per block
    lease-started: uint,
    developed-at: uint
  }
)

;; Resource deposits per player per island
(define-map player-resources
  { island-id: uint, player: principal }
  { amount: uint }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    guild-id: uint,
    proposer: principal,
    description: (string-ascii 256),
    proposal-type: (string-ascii 32), ;; "development" | "expansion" | "allocation" | "defense"
    target-island: (optional uint),
    requested-amount: uint,
    votes-for: uint,
    votes-against: uint,
    status: (string-ascii 16),        ;; "active" | "passed" | "rejected"
    created-at: uint,
    closes-at: uint
  }
)

;; Track who has voted on each proposal
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { voted: bool, weight: uint }
)

;; ============================================================
;; DATA VARIABLES
;; ============================================================

(define-data-var next-guild-id uint u1)
(define-data-var next-island-id uint u1)
(define-data-var next-proposal-id uint u1)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-guild-member (guild-id uint) (user principal))
  (is-some (map-get? guild-members { guild-id: guild-id, member: user }))
)

(define-private (get-member-weight (guild-id uint) (user principal))
  (default-to u0
    (get governance-weight
      (map-get? guild-members { guild-id: guild-id, member: user })
    )
  )
)

;; Proof-of-Collaboration: reward scales with contribution ratio
(define-private (calculate-reward (contributions uint) (total-contributions uint))
  (if (is-eq total-contributions u0)
    BASE-REWARD
    (/ (* contributions BASE-REWARD) total-contributions)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - Guild Management
;; ============================================================

;; Create a new guild
(define-public (create-guild (name (string-ascii 64)))
  (let
    (
      (guild-id (var-get next-guild-id))
    )
    (map-set guilds
      { guild-id: guild-id }
      {
        name: name,
        founder: tx-sender,
        member-count: u1,
        total-contributions: u0,
        treasury: u0,
        created-at: block-height
      }
    )
    ;; Founder is automatically a member
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      {
        joined-at: block-height,
        contributions: u0,
        governance-weight: u10
      }
    )
    (var-set next-guild-id (+ guild-id u1))
    (ok guild-id)
  )
)

;; Join an existing guild (open enrollment)
(define-public (join-guild (guild-id uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
    )
    (asserts! (not (is-guild-member guild-id tx-sender)) ERR-ALREADY-MEMBER)
    (asserts! (< (get member-count guild) MAX-GUILD-MEMBERS) ERR-NOT-AUTHORIZED)

    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      {
        joined-at: block-height,
        contributions: u0,
        governance-weight: u1
      }
    )
    (map-set guilds
      { guild-id: guild-id }
      (merge guild { member-count: (+ (get member-count guild) u1) })
    )
    (ok true)
  )
)

;; Leave a guild
(define-public (leave-guild (guild-id uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
    )
    (asserts! (is-guild-member guild-id tx-sender) ERR-NOT-MEMBER)
    (asserts! (not (is-eq tx-sender (get founder guild))) ERR-NOT-AUTHORIZED)

    (map-delete guild-members { guild-id: guild-id, member: tx-sender })
    (map-set guilds
      { guild-id: guild-id }
      (merge guild { member-count: (- (get member-count guild) u1) })
    )
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - Island Territory
;; ============================================================

;; Claim (mint) a new island for a guild (founder or contract-owner only)
(define-public (claim-island (guild-id uint) (name (string-ascii 64)) (resource-level uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
      (island-id (var-get next-island-id))
    )
    (asserts! (is-eq tx-sender (get founder guild)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= resource-level u1) (<= resource-level u100)) ERR-INVALID-AMOUNT)

    (try! (nft-mint? island-territory island-id tx-sender))
    (map-set islands
      { island-id: island-id }
      {
        guild-id: guild-id,
        name: name,
        resource-level: resource-level,
        defense-rating: u10,
        is-leased: false,
        lessee-guild: none,
        lease-rate: u0,
        lease-started: u0,
        developed-at: block-height
      }
    )
    (var-set next-island-id (+ island-id u1))
    (ok island-id)
  )
)

;; Lease an island to another guild for passive income
(define-public (lease-island (island-id uint) (lessee-guild-id uint) (rate uint))
  (let
    (
      (island (unwrap! (map-get? islands { island-id: island-id }) ERR-ISLAND-NOT-FOUND))
      (guild (unwrap! (map-get? guilds { guild-id: (get guild-id island) }) ERR-GUILD-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get founder guild)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-leased island)) ERR-ISLAND-ALREADY-LEASED)
    (asserts! (is-some (map-get? guilds { guild-id: lessee-guild-id })) ERR-GUILD-NOT-FOUND)
    (asserts! (> rate u0) ERR-INVALID-AMOUNT)

    (map-set islands
      { island-id: island-id }
      (merge island {
        is-leased: true,
        lessee-guild: (some lessee-guild-id),
        lease-rate: rate,
        lease-started: block-height
      })
    )
    (ok true)
  )
)

;; End an island lease and collect accrued rent
(define-public (end-lease (island-id uint))
  (let
    (
      (island (unwrap! (map-get? islands { island-id: island-id }) ERR-ISLAND-NOT-FOUND))
      (guild (unwrap! (map-get? guilds { guild-id: (get guild-id island) }) ERR-GUILD-NOT-FOUND))
      (blocks-leased (- block-height (get lease-started island)))
      (rent-earned (* blocks-leased (get lease-rate island)))
    )
    (asserts! (is-eq tx-sender (get founder guild)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-leased island) ERR-ISLAND-NOT-LEASED)

    ;; Mint rent as LOOT tokens to the guild founder
    (try! (ft-mint? loot-token rent-earned tx-sender))

    (map-set islands
      { island-id: island-id }
      (merge island {
        is-leased: false,
        lessee-guild: none,
        lease-rate: u0,
        lease-started: u0
      })
    )
    (ok rent-earned)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - Proof-of-Collaboration (Resource Mining)
;; ============================================================

;; Record a contribution (resource mining) and earn LOOT tokens
(define-public (contribute-resources (guild-id uint) (island-id uint) (amount uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
      (island (unwrap! (map-get? islands { island-id: island-id }) ERR-ISLAND-NOT-FOUND))
      (member (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) ERR-NOT-MEMBER))
      (current-resources (default-to { amount: u0 }
        (map-get? player-resources { island-id: island-id, player: tx-sender })
      ))
      (reward (calculate-reward amount (+ (get total-contributions guild) amount)))
    )
    (asserts! (is-eq (get guild-id island) guild-id) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)

    ;; Update player resource deposit
    (map-set player-resources
      { island-id: island-id, player: tx-sender }
      { amount: (+ (get amount current-resources) amount) }
    )

    ;; Update member contribution and governance weight
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      (merge member {
        contributions: (+ (get contributions member) amount),
        governance-weight: (+ (get governance-weight member) u1)
      })
    )

    ;; Update guild totals
    (map-set guilds
      { guild-id: guild-id }
      (merge guild {
        total-contributions: (+ (get total-contributions guild) amount)
      })
    )

    ;; Mint LOOT reward proportional to contribution
    (try! (ft-mint? loot-token reward tx-sender))
    (ok reward)
  )
)

;; Deposit LOOT tokens into guild treasury
(define-public (deposit-to-treasury (guild-id uint) (amount uint))
  (let
    (
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
    )
    (asserts! (is-guild-member guild-id tx-sender) ERR-NOT-MEMBER)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)

    (try! (ft-transfer? loot-token amount tx-sender (as-contract tx-sender)))
    (map-set guilds
      { guild-id: guild-id }
      (merge guild { treasury: (+ (get treasury guild) amount) })
    )
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - Governance
;; ============================================================

;; Create a governance proposal
(define-public (create-proposal
    (guild-id uint)
    (description (string-ascii 256))
    (proposal-type (string-ascii 32))
    (target-island (optional uint))
    (requested-amount uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (member (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) ERR-NOT-MEMBER))
    )
    (asserts! (>= (get governance-weight member) u5) ERR-NOT-AUTHORIZED)

    (map-set proposals
      { proposal-id: proposal-id }
      {
        guild-id: guild-id,
        proposer: tx-sender,
        description: description,
        proposal-type: proposal-type,
        target-island: target-island,
        requested-amount: requested-amount,
        votes-for: u0,
        votes-against: u0,
        status: "active",
        created-at: block-height,
        closes-at: (+ block-height PROPOSAL-DURATION)
      }
    )
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a governance proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (guild-id (get guild-id proposal))
      (member (unwrap! (map-get? guild-members { guild-id: guild-id, member: tx-sender }) ERR-NOT-MEMBER))
      (weight (get governance-weight member))
    )
    (asserts! (is-eq (get status proposal) "active") ERR-PROPOSAL-CLOSED)
    (asserts! (<= block-height (get closes-at proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)

    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { voted: true, weight: weight }
    )

    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) weight) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) weight))
      })
    )
    (ok true)
  )
)

;; Finalize a proposal after voting period
(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (guild-id (get guild-id proposal))
      (guild (unwrap! (map-get? guilds { guild-id: guild-id }) ERR-GUILD-NOT-FOUND))
      (passed (> (get votes-for proposal) (get votes-against proposal)))
    )
    (asserts! (is-eq (get status proposal) "active") ERR-PROPOSAL-CLOSED)
    (asserts! (> block-height (get closes-at proposal)) ERR-NOT-AUTHORIZED)
    (asserts! (is-guild-member guild-id tx-sender) ERR-NOT-MEMBER)

    ;; If passed and it's a treasury allocation, distribute funds
    (if (and passed (is-eq (get proposal-type proposal) "allocation"))
      (begin
        (asserts! (<= (get requested-amount proposal) (get treasury guild)) ERR-INSUFFICIENT-TOKENS)
        (try! (as-contract
          (ft-transfer? loot-token (get requested-amount proposal) tx-sender (get proposer proposal))
        ))
        (map-set guilds
          { guild-id: guild-id }
          (merge guild { treasury: (- (get treasury guild) (get requested-amount proposal)) })
        )
        true
      )
      false
    )

    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { status: (if passed "passed" "rejected") })
    )
    (ok passed)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-guild (guild-id uint))
  (map-get? guilds { guild-id: guild-id })
)

(define-read-only (get-member-info (guild-id uint) (member principal))
  (map-get? guild-members { guild-id: guild-id, member: member })
)

(define-read-only (get-island (island-id uint))
  (map-get? islands { island-id: island-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-player-resources (island-id uint) (player principal))
  (default-to { amount: u0 }
    (map-get? player-resources { island-id: island-id, player: player })
  )
)

(define-read-only (get-loot-balance (user principal))
  (ft-get-balance loot-token user)
)

(define-read-only (get-loot-supply)
  (ft-get-supply loot-token)
)

(define-read-only (get-island-owner (island-id uint))
  (nft-get-owner? island-territory island-id)
)
