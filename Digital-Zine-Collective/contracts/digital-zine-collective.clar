;; Digital Zine Collective - Independent publication network with creator rewards
;; A decentralized platform for creators to publish zines and earn rewards

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-EXISTS (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-VOTING-ENDED (err u106))
(define-constant ERR-INVALID-RECIPIENT (err u107))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant REWARD-POOL-PERCENTAGE u10) ;; 10% of revenue goes to reward pool
(define-constant VOTING-PERIOD u1008) ;; ~1 week in blocks
(define-constant MIN-STAKE-AMOUNT u1000000) ;; 1 STX minimum stake

;; Data variables
(define-data-var next-zine-id uint u1)
(define-data-var next-creator-id uint u1)
(define-data-var total-reward-pool uint u0)
(define-data-var current-voting-round uint u1)

;; Data maps
(define-map zines
  { zine-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    ipfs-hash: (string-ascii 100),
    price: uint,
    total-sales: uint,
    creation-block: uint,
    is-active: bool
  }
)

(define-map creators
  { creator: principal }
  {
    creator-id: uint,
    total-earnings: uint,
    zine-count: uint,
    reputation-score: uint,
    stake-amount: uint,
    join-block: uint
  }
)

(define-map zine-purchases
  { zine-id: uint, buyer: principal }
  { purchase-block: uint, amount-paid: uint }
)

(define-map creator-votes
  { voting-round: uint, voter: principal }
  { voted-creator: principal, vote-weight: uint }
)

(define-map round-votes
  { voting-round: uint, creator: principal }
  { total-votes: uint, vote-count: uint }
)

(define-map voting-rounds
  { round-id: uint }
  { start-block: uint, end-block: uint, total-pool: uint, is-finalized: bool }
)

(define-map creator-rewards
  { creator: principal, round-id: uint }
  { reward-amount: uint, is-claimed: bool }
)

;; Read-only functions
(define-read-only (get-zine (zine-id uint))
  (map-get? zines { zine-id: zine-id })
)

(define-read-only (get-creator-info (creator principal))
  (map-get? creators { creator: creator })
)

(define-read-only (get-zine-purchase (zine-id uint) (buyer principal))
  (map-get? zine-purchases { zine-id: zine-id, buyer: buyer })
)

(define-read-only (get-current-reward-pool)
  (var-get total-reward-pool)
)

(define-read-only (get-current-voting-round)
  (var-get current-voting-round)
)

(define-read-only (has-purchased-zine (zine-id uint) (buyer principal))
  (is-some (map-get? zine-purchases { zine-id: zine-id, buyer: buyer }))
)

(define-read-only (get-voting-round-info (round-id uint))
  (map-get? voting-rounds { round-id: round-id })
)

(define-read-only (get-creator-votes-in-round (round-id uint) (creator principal))
  (map-get? round-votes { voting-round: round-id, creator: creator })
)

;; Private functions
(define-private (distribute-sale-proceeds (amount uint) (creator principal))
  (let (
    (reward-amount (/ (* amount REWARD-POOL-PERCENTAGE) u100))
    (creator-amount (- amount reward-amount))
  )
    (begin
      ;; Add to reward pool
      (var-set total-reward-pool (+ (var-get total-reward-pool) reward-amount))
      
      ;; Update creator earnings
      (match (map-get? creators { creator: creator })
        creator-data
        (map-set creators
          { creator: creator }
          (merge creator-data { total-earnings: (+ (get total-earnings creator-data) creator-amount) })
        )
        false
      )
      
      ;; Transfer to creator
      (try! (stx-transfer? creator-amount tx-sender creator))
      (ok true)
    )
  )
)

;; Public functions
(define-public (register-creator (stake-amount uint))
  (let (
    (creator-id (var-get next-creator-id))
  )
    (asserts! (>= stake-amount MIN-STAKE-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? creators { creator: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Register creator
    (map-set creators
      { creator: tx-sender }
      {
        creator-id: creator-id,
        total-earnings: u0,
        zine-count: u0,
        reputation-score: u100, ;; Starting reputation
        stake-amount: stake-amount,
        join-block: block-height
      }
    )
    
    (var-set next-creator-id (+ creator-id u1))
    (ok creator-id)
  )
)

(define-public (publish-zine (title (string-ascii 100)) (description (string-ascii 500)) (ipfs-hash (string-ascii 100)) (price uint))
  (let (
    (zine-id (var-get next-zine-id))
  )
    (asserts! (is-some (map-get? creators { creator: tx-sender })) ERR-NOT-AUTHORIZED)
    (asserts! (> price u0) ERR-INVALID-AMOUNT)
    
    ;; Create zine
    (map-set zines
      { zine-id: zine-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        ipfs-hash: ipfs-hash,
        price: price,
        total-sales: u0,
        creation-block: block-height,
        is-active: true
      }
    )
    
    ;; Update creator zine count
    (match (map-get? creators { creator: tx-sender })
      creator-data
      (map-set creators
        { creator: tx-sender }
        (merge creator-data { zine-count: (+ (get zine-count creator-data) u1) })
      )
      false
    )
    
    (var-set next-zine-id (+ zine-id u1))
    (ok zine-id)
  )
)

(define-public (purchase-zine (zine-id uint))
  (match (map-get? zines { zine-id: zine-id })
    zine-data
    (begin
      (asserts! (get is-active zine-data) ERR-NOT-FOUND)
      (asserts! (is-none (map-get? zine-purchases { zine-id: zine-id, buyer: tx-sender })) ERR-ALREADY-EXISTS)
      
      ;; Record purchase
      (map-set zine-purchases
        { zine-id: zine-id, buyer: tx-sender }
        { purchase-block: block-height, amount-paid: (get price zine-data) }
      )
      
      ;; Update zine sales
      (map-set zines
        { zine-id: zine-id }
        (merge zine-data { total-sales: (+ (get total-sales zine-data) u1) })
      )
      
      ;; Distribute proceeds
      (try! (distribute-sale-proceeds (get price zine-data) (get creator zine-data)))
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

(define-public (vote-for-creator (creator principal) (vote-weight uint))
  (let (
    (current-round (var-get current-voting-round))
    (voter-data (unwrap! (map-get? creators { creator: tx-sender }) ERR-NOT-AUTHORIZED))
  )
    (asserts! (is-some (map-get? creators { creator: creator })) ERR-INVALID-RECIPIENT)
    (asserts! (is-none (map-get? creator-votes { voting-round: current-round, voter: tx-sender })) ERR-ALREADY-VOTED)
    (asserts! (<= vote-weight (get stake-amount voter-data)) ERR-INSUFFICIENT-BALANCE)
    
    ;; Record vote
    (map-set creator-votes
      { voting-round: current-round, voter: tx-sender }
      { voted-creator: creator, vote-weight: vote-weight }
    )
    
    ;; Update vote tally
    (match (map-get? round-votes { voting-round: current-round, creator: creator })
      existing-votes
      (map-set round-votes
        { voting-round: current-round, creator: creator }
        {
          total-votes: (+ (get total-votes existing-votes) vote-weight),
          vote-count: (+ (get vote-count existing-votes) u1)
        }
      )
      (map-set round-votes
        { voting-round: current-round, creator: creator }
        { total-votes: vote-weight, vote-count: u1 }
      )
    )
    
    (ok true)
  )
)

(define-public (start-new-voting-round)
  (let (
    (current-round (var-get current-voting-round))
    (reward-pool (var-get total-reward-pool))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    ;; Finalize current round
    (map-set voting-rounds
      { round-id: current-round }
      {
        start-block: (- block-height VOTING-PERIOD),
        end-block: block-height,
        total-pool: reward-pool,
        is-finalized: true
      }
    )
    
    ;; Start new round
    (var-set current-voting-round (+ current-round u1))
    (var-set total-reward-pool u0)
    
    (ok (+ current-round u1))
  )
)

(define-public (claim-reward (round-id uint))
  (match (map-get? creator-rewards { creator: tx-sender, round-id: round-id })
    reward-data
    (begin
      (asserts! (not (get is-claimed reward-data)) ERR-ALREADY-EXISTS)
      (asserts! (> (get reward-amount reward-data) u0) ERR-INVALID-AMOUNT)
      
      ;; Mark as claimed
      (map-set creator-rewards
        { creator: tx-sender, round-id: round-id }
        (merge reward-data { is-claimed: true })
      )
      
      ;; Transfer reward
      (try! (as-contract (stx-transfer? (get reward-amount reward-data) tx-sender tx-sender)))
      (ok (get reward-amount reward-data))
    )
    ERR-NOT-FOUND
  )
)

(define-public (update-zine-status (zine-id uint) (is-active bool))
  (match (map-get? zines { zine-id: zine-id })
    zine-data
    (begin
      (asserts! (is-eq tx-sender (get creator zine-data)) ERR-NOT-AUTHORIZED)
      
      (map-set zines
        { zine-id: zine-id }
        (merge zine-data { is-active: is-active })
      )
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

;; Initialize contract
(begin
  (map-set voting-rounds
    { round-id: u1 }
    {
      start-block: block-height,
      end-block: (+ block-height VOTING-PERIOD),
      total-pool: u0,
      is-finalized: false
    }
  )
)