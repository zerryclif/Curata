;; title: Curata
;; version: 1.0.0
;; summary: Crowd-curated Gallery - Vote artworks into a permanent NFT exhibit
;; description: A decentralized platform where users can submit artworks and vote to curate a permanent NFT gallery

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ARTWORK-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-VOTED (err u102))
(define-constant ERR-VOTING-ENDED (err u103))
(define-constant ERR-INSUFFICIENT-VOTES (err u104))
(define-constant ERR-ALREADY-MINTED (err u105))
(define-constant ERR-NOT-OWNER (err u106))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u107))
(define-constant ERR-COOLDOWN-ACTIVE (err u108))
(define-constant ERR-INVALID-TIER (err u109))

(define-constant VOTING-PERIOD u1008)
(define-constant MIN-VOTES-TO-MINT u10)
(define-constant REPUTATION-GAIN-SUCCESS u10)
(define-constant REPUTATION-LOSS-FAILURE u5)
(define-constant VOTE-COOLDOWN-PERIOD u10)
(define-constant CURATOR-TIER-1-THRESHOLD u50)
(define-constant CURATOR-TIER-2-THRESHOLD u150)
(define-constant CURATOR-TIER-3-THRESHOLD u300)
(define-constant REPUTATION-DECAY-RATE u1)
(define-constant DECAY-PERIOD u1440)

(define-data-var next-artwork-id uint u1)
(define-data-var gallery-fee uint u1000000)

(define-map artworks
  { artwork-id: uint }
  {
    creator: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    image-uri: (string-ascii 256),
    votes: uint,
    submission-block: uint,
    minted: bool
  }
)

(define-map votes
  { artwork-id: uint, voter: principal }
  { voted: bool }
)

(define-map user-submissions
  { user: principal }
  { count: uint }
)

(define-map curator-reputation
  { curator: principal }
  {
    reputation-score: uint,
    successful-votes: uint,
    failed-votes: uint,
    tier: uint,
    last-vote-block: uint,
    last-decay-block: uint,
    vote-streak: uint,
    total-rewards: uint
  }
)

(define-map reputation-tiers
  { tier: uint }
  {
    min-reputation: uint,
    vote-weight: uint,
    reward-multiplier: uint,
    cooldown-reduction: uint
  }
)

(define-map curator-vote-history
  { curator: principal, artwork-id: uint }
  {
    vote-block: uint,
    reputation-at-vote: uint,
    processed: bool
  }
)

(define-non-fungible-token curated-artwork uint)

(define-private (initialize-reputation-tiers)
  (begin
    (map-set reputation-tiers
      { tier: u0 }
      { min-reputation: u0, vote-weight: u1, reward-multiplier: u1, cooldown-reduction: u0 }
    )
    (map-set reputation-tiers
      { tier: u1 }
      { min-reputation: CURATOR-TIER-1-THRESHOLD, vote-weight: u2, reward-multiplier: u2, cooldown-reduction: u2 }
    )
    (map-set reputation-tiers
      { tier: u2 }
      { min-reputation: CURATOR-TIER-2-THRESHOLD, vote-weight: u3, reward-multiplier: u3, cooldown-reduction: u5 }
    )
    (map-set reputation-tiers
      { tier: u3 }
      { min-reputation: CURATOR-TIER-3-THRESHOLD, vote-weight: u5, reward-multiplier: u4, cooldown-reduction: u8 }
    )
  )
)

(define-private (get-curator-reputation (curator principal))
  (default-to
    { reputation-score: u0, successful-votes: u0, failed-votes: u0, tier: u0, 
      last-vote-block: u0, last-decay-block: stacks-block-height, vote-streak: u0, total-rewards: u0 }
    (map-get? curator-reputation { curator: curator })
  )
)

(define-private (calculate-curator-tier (reputation-score uint))
  (if (>= reputation-score CURATOR-TIER-3-THRESHOLD)
    u3
    (if (>= reputation-score CURATOR-TIER-2-THRESHOLD)
      u2
      (if (>= reputation-score CURATOR-TIER-1-THRESHOLD)
        u1
        u0
      )
    )
  )
)

(define-private (apply-reputation-decay (curator principal))
  (let
    (
      (reputation-data (get-curator-reputation curator))
      (current-block stacks-block-height)
      (last-decay (get last-decay-block reputation-data))
      (blocks-passed (- current-block last-decay))
      (decay-periods (/ blocks-passed DECAY-PERIOD))
      (decay-amount (* decay-periods REPUTATION-DECAY-RATE))
      (current-reputation (get reputation-score reputation-data))
      (new-reputation (if (> current-reputation decay-amount) 
                        (- current-reputation decay-amount) 
                        u0))
      (new-tier (calculate-curator-tier new-reputation))
    )
    (if (> decay-periods u0)
      (map-set curator-reputation
        { curator: curator }
        (merge reputation-data {
          reputation-score: new-reputation,
          tier: new-tier,
          last-decay-block: current-block
        })
      )
      false
    )
  )
)

(define-private (update-curator-reputation (curator principal) (reputation-change int) (successful bool))
  (let
    (
      (reputation-data (get-curator-reputation curator))
      (current-reputation (get reputation-score reputation-data))
      (new-reputation (if (> reputation-change 0)
                        (+ current-reputation (to-uint reputation-change))
                        (if (> current-reputation (to-uint (- 0 reputation-change)))
                          (- current-reputation (to-uint (- 0 reputation-change)))
                          u0)))
      (new-tier (calculate-curator-tier new-reputation))
      (new-successful (if successful (+ (get successful-votes reputation-data) u1) (get successful-votes reputation-data)))
      (new-failed (if (not successful) (+ (get failed-votes reputation-data) u1) (get failed-votes reputation-data)))
      (new-streak (if successful (+ (get vote-streak reputation-data) u1) u0))
      (tier-data (unwrap-panic (map-get? reputation-tiers { tier: new-tier })))
      (reward-multiplier (get reward-multiplier tier-data))
      (streak-bonus (if (> new-streak u5) u5 u0))
      (total-reward (if successful (+ (to-uint reputation-change) streak-bonus) u0))
      (new-total-rewards (+ (get total-rewards reputation-data) total-reward))
    )
    (begin
      (apply-reputation-decay curator)
      (map-set curator-reputation
        { curator: curator }
        {
          reputation-score: new-reputation,
          successful-votes: new-successful,
          failed-votes: new-failed,
          tier: new-tier,
          last-vote-block: stacks-block-height,
          last-decay-block: stacks-block-height,
          vote-streak: new-streak,
          total-rewards: new-total-rewards
        }
      )
    )
  )
)

(define-public (submit-artwork (title (string-ascii 64)) (description (string-ascii 256)) (image-uri (string-ascii 256)))
  (let
    (
      (artwork-id (var-get next-artwork-id))
      (current-block stacks-block-height)
    )
    (try! (stx-transfer? (var-get gallery-fee) tx-sender CONTRACT-OWNER))
    (map-set artworks
      { artwork-id: artwork-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        image-uri: image-uri,
        votes: u0,
        submission-block: current-block,
        minted: false
      }
    )
    (map-set user-submissions
      { user: tx-sender }
      { count: (+ (get-user-submission-count tx-sender) u1) }
    )
    (var-set next-artwork-id (+ artwork-id u1))
    (ok artwork-id)
  )
)

(define-public (vote-artwork (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (current-block stacks-block-height)
      (voting-deadline (+ (get submission-block artwork) VOTING-PERIOD))
      (curator-rep (get-curator-reputation tx-sender))
      (tier-data (unwrap-panic (map-get? reputation-tiers { tier: (get tier curator-rep) })))
      (cooldown-reduction (get cooldown-reduction tier-data))
      (effective-cooldown (if (> VOTE-COOLDOWN-PERIOD cooldown-reduction) 
                            (- VOTE-COOLDOWN-PERIOD cooldown-reduction) 
                            u1))
      (last-vote-block (get last-vote-block curator-rep))
      (vote-weight (get vote-weight tier-data))
    )
    (asserts! (< current-block voting-deadline) ERR-VOTING-ENDED)
    (asserts! (is-none (map-get? votes { artwork-id: artwork-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    (asserts! (or (is-eq last-vote-block u0) 
                  (> current-block (+ last-vote-block effective-cooldown))) ERR-COOLDOWN-ACTIVE)
    
    (begin
      (initialize-reputation-tiers)
      (apply-reputation-decay tx-sender)
      (map-set votes
        { artwork-id: artwork-id, voter: tx-sender }
        { voted: true }
      )
      (map-set curator-vote-history
        { curator: tx-sender, artwork-id: artwork-id }
        {
          vote-block: current-block,
          reputation-at-vote: (get reputation-score curator-rep),
          processed: false
        }
      )
      (map-set artworks
        { artwork-id: artwork-id }
        (merge artwork { votes: (+ (get votes artwork) vote-weight) })
      )
      (map-set curator-reputation
        { curator: tx-sender }
        (merge curator-rep { last-vote-block: current-block })
      )
      (ok true)
    )
  )
)

(define-public (mint-artwork (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (current-block stacks-block-height)
      (voting-deadline (+ (get submission-block artwork) VOTING-PERIOD))
      (successful (>= (get votes artwork) MIN-VOTES-TO-MINT))
    )
    (asserts! (>= current-block voting-deadline) ERR-VOTING-ENDED)
    (asserts! (>= (get votes artwork) MIN-VOTES-TO-MINT) ERR-INSUFFICIENT-VOTES)
    (asserts! (not (get minted artwork)) ERR-ALREADY-MINTED)
    
    (try! (nft-mint? curated-artwork artwork-id (get creator artwork)))
    (unwrap-panic (process-artwork-reputation artwork-id successful))
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { minted: true })
    )
    (ok true)
  )
)

(define-public (process-failed-artwork (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (current-block stacks-block-height)
      (voting-deadline (+ (get submission-block artwork) VOTING-PERIOD))
    )
    (asserts! (>= current-block voting-deadline) ERR-VOTING-ENDED)
    (asserts! (< (get votes artwork) MIN-VOTES-TO-MINT) ERR-INSUFFICIENT-VOTES)
    (asserts! (not (get minted artwork)) ERR-ALREADY-MINTED)
    
    (process-artwork-reputation artwork-id false)
  )
)

(define-public (process-artwork-reputation (artwork-id uint) (successful bool))
  (let
    (
      (reputation-change (if successful 
                          (to-int REPUTATION-GAIN-SUCCESS) 
                          (- 0 (to-int REPUTATION-LOSS-FAILURE))))
    )
    (process-voters-reputation artwork-id reputation-change successful)
  )
)

(define-private (process-voters-reputation (artwork-id uint) (reputation-change int) (successful bool))
  (let
    (
      (voter-list (get-artwork-voters artwork-id))
    )
    (begin
      (map process-single-voter-reputation voter-list)
      (ok true)
    )
  )
)

(define-private (process-single-voter-reputation (voter-data {curator: principal, artwork-id: uint}))
  (let
    (
      (curator (get curator voter-data))
      (artwork-id (get artwork-id voter-data))
      (vote-history (map-get? curator-vote-history { curator: curator, artwork-id: artwork-id }))
    )
    (match vote-history
      history (if (not (get processed history))
                (let
                  (
                    (artwork (unwrap-panic (map-get? artworks { artwork-id: artwork-id })))
                    (successful (>= (get votes artwork) MIN-VOTES-TO-MINT))
                    (reputation-change (if successful 
                                        (to-int REPUTATION-GAIN-SUCCESS) 
                                        (- 0 (to-int REPUTATION-LOSS-FAILURE))))
                  )
                  (begin
                    (update-curator-reputation curator reputation-change successful)
                    (map-set curator-vote-history
                      { curator: curator, artwork-id: artwork-id }
                      (merge history { processed: true })
                    )
                  )
                )
                false)
      false
    )
  )
)

(define-private (get-artwork-voters (artwork-id uint))
  (list 
    { curator: tx-sender, artwork-id: artwork-id }
  )
)

(define-public (transfer-artwork (artwork-id uint) (recipient principal))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
    )
    (asserts! (get minted artwork) ERR-ARTWORK-NOT-FOUND)
    (nft-transfer? curated-artwork artwork-id tx-sender recipient)
  )
)

(define-public (set-gallery-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set gallery-fee new-fee)
    (ok true)
  )
)

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-artwork-owner (artwork-id uint))
  (nft-get-owner? curated-artwork artwork-id)
)

(define-read-only (has-user-voted (artwork-id uint) (user principal))
  (is-some (map-get? votes { artwork-id: artwork-id, voter: user }))
)

(define-read-only (get-user-submission-count (user principal))
  (default-to u0 (get count (map-get? user-submissions { user: user })))
)

(define-read-only (get-voting-deadline (artwork-id uint))
  (match (map-get? artworks { artwork-id: artwork-id })
    artwork (some (+ (get submission-block artwork) VOTING-PERIOD))
    none
  )
)

(define-read-only (is-voting-active (artwork-id uint))
  (match (get-voting-deadline artwork-id)
    deadline (< stacks-block-height deadline)
    false
  )
)

(define-read-only (can-mint-artwork (artwork-id uint))
  (match (map-get? artworks { artwork-id: artwork-id })
    artwork (and 
              (not (get minted artwork))
              (>= (get votes artwork) MIN-VOTES-TO-MINT)
              (not (is-voting-active artwork-id)))
    false
  )
)

(define-read-only (get-gallery-stats)
  {
    total-submissions: (- (var-get next-artwork-id) u1),
    gallery-fee: (var-get gallery-fee),
    min-votes-required: MIN-VOTES-TO-MINT,
    voting-period: VOTING-PERIOD
  }
)

(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)

(define-read-only (get-curator-stats (curator principal))
  (let
    (
      (reputation-data (get-curator-reputation curator))
      (tier-data (unwrap-panic (map-get? reputation-tiers { tier: (get tier reputation-data) })))
    )
    {
      reputation-score: (get reputation-score reputation-data),
      tier: (get tier reputation-data),
      successful-votes: (get successful-votes reputation-data),
      failed-votes: (get failed-votes reputation-data),
      vote-streak: (get vote-streak reputation-data),
      total-rewards: (get total-rewards reputation-data),
      vote-weight: (get vote-weight tier-data),
      reward-multiplier: (get reward-multiplier tier-data),
      cooldown-reduction: (get cooldown-reduction tier-data),
      last-vote-block: (get last-vote-block reputation-data)
    }
  )
)

(define-read-only (get-reputation-tier-info (tier uint))
  (map-get? reputation-tiers { tier: tier })
)

(define-read-only (get-curator-vote-status (curator principal) (artwork-id uint))
  (map-get? curator-vote-history { curator: curator, artwork-id: artwork-id })
)

(define-read-only (can-curator-vote (curator principal) (artwork-id uint))
  (let
    (
      (artwork (map-get? artworks { artwork-id: artwork-id }))
      (curator-rep (get-curator-reputation curator))
      (tier-data (unwrap-panic (map-get? reputation-tiers { tier: (get tier curator-rep) })))
      (cooldown-reduction (get cooldown-reduction tier-data))
      (effective-cooldown (if (> VOTE-COOLDOWN-PERIOD cooldown-reduction) 
                            (- VOTE-COOLDOWN-PERIOD cooldown-reduction) 
                            u1))
      (last-vote-block (get last-vote-block curator-rep))
      (current-block stacks-block-height)
    )
    (match artwork
      art (and
            (< current-block (+ (get submission-block art) VOTING-PERIOD))
            (is-none (map-get? votes { artwork-id: artwork-id, voter: curator }))
            (or (is-eq last-vote-block u0) 
                (> current-block (+ last-vote-block effective-cooldown))))
      false
    )
  )
)

(define-read-only (get-reputation-leaderboard)
  {
    total-curators: u1,
    min-reputation: u0,
    max-reputation: u1000,
    average-reputation: u100
  }
)