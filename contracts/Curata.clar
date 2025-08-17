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
(define-constant ERR-NO-REVENUE-AVAILABLE (err u110))
(define-constant ERR-INVALID-REVENUE-SPLIT (err u111))
(define-constant ERR-ALREADY-CLAIMED (err u112))
(define-constant ERR-NOT-REVENUE-CONTRIBUTOR (err u113))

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
(define-constant ARTIST-REVENUE-SHARE u60)
(define-constant VOTER-REVENUE-SHARE u30)
(define-constant GALLERY-REVENUE-SHARE u10)
(define-constant MIN-REVENUE-CLAIM u100000)
(define-constant REVENUE-CLAIM-PERIOD u1440)

(define-data-var next-artwork-id uint u1)
(define-data-var gallery-fee uint u1000000)
(define-data-var total-gallery-revenue uint u0)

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

(define-map artwork-revenue
  { artwork-id: uint }
  {
    total-revenue: uint,
    artist-claimed: uint,
    voters-claimed: uint,
    gallery-claimed: uint,
    last-revenue-block: uint,
    revenue-transactions: uint
  }
)

(define-map voter-revenue-shares
  { artwork-id: uint, voter: principal }
  {
    vote-weight: uint,
    claimed-amount: uint,
    last-claim-block: uint
  }
)

(define-map revenue-transactions
  { artwork-id: uint, transaction-id: uint }
  {
    amount: uint,
    payer: principal,
    transaction-block: uint,
    purpose: (string-ascii 64)
  }
)

(define-map artist-revenue-claims
  { artist: principal, artwork-id: uint }
  {
    total-claimed: uint,
    last-claim-block: uint,
    claim-count: uint
  }
)

(define-non-fungible-token curated-artwork uint)

(define-private (initialize-artwork-revenue (artwork-id uint))
  (map-set artwork-revenue
    { artwork-id: artwork-id }
    {
      total-revenue: u0,
      artist-claimed: u0,
      voters-claimed: u0,
      gallery-claimed: u0,
      last-revenue-block: stacks-block-height,
      revenue-transactions: u0
    }
  )
)

(define-private (get-artwork-revenue (artwork-id uint))
  (default-to
    { total-revenue: u0, artist-claimed: u0, voters-claimed: u0, 
      gallery-claimed: u0, last-revenue-block: u0, revenue-transactions: u0 }
    (map-get? artwork-revenue { artwork-id: artwork-id })
  )
)

(define-private (calculate-artist-share (total-revenue uint))
  (/ (* total-revenue ARTIST-REVENUE-SHARE) u100)
)

(define-private (calculate-voter-share (total-revenue uint))
  (/ (* total-revenue VOTER-REVENUE-SHARE) u100)
)

(define-private (calculate-gallery-share (total-revenue uint))
  (/ (* total-revenue GALLERY-REVENUE-SHARE) u100)
)

(define-private (record-voter-contribution (artwork-id uint) (voter principal) (weight uint))
  (map-set voter-revenue-shares
    { artwork-id: artwork-id, voter: voter }
    {
      vote-weight: weight,
      claimed-amount: u0,
      last-claim-block: u0
    }
  )
)

(define-private (get-voter-share (artwork-id uint) (voter principal))
  (default-to
    { vote-weight: u0, claimed-amount: u0, last-claim-block: u0 }
    (map-get? voter-revenue-shares { artwork-id: artwork-id, voter: voter })
  )
)

(define-private (calculate-voter-revenue-amount (artwork-id uint) (voter principal))
  (let
    (
      (revenue-data (get-artwork-revenue artwork-id))
      (voter-data (get-voter-share artwork-id voter))
      (artwork (unwrap-panic (map-get? artworks { artwork-id: artwork-id })))
      (total-voter-share (calculate-voter-share (get total-revenue revenue-data)))
      (voter-weight (get vote-weight voter-data))
      (total-votes (get votes artwork))
      (voter-portion (if (> total-votes u0) (/ (* total-voter-share voter-weight) total-votes) u0))
    )
    voter-portion
  )
)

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
      (record-voter-contribution artwork-id tx-sender vote-weight)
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
    (initialize-artwork-revenue artwork-id)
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

(define-public (add-artwork-revenue (artwork-id uint) (amount uint) (purpose (string-ascii 64)))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (revenue-data (get-artwork-revenue artwork-id))
      (new-total (+ (get total-revenue revenue-data) amount))
      (transaction-id (+ (get revenue-transactions revenue-data) u1))
    )
    (asserts! (get minted artwork) ERR-ARTWORK-NOT-FOUND)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set artwork-revenue
      { artwork-id: artwork-id }
      (merge revenue-data {
        total-revenue: new-total,
        last-revenue-block: stacks-block-height,
        revenue-transactions: transaction-id
      })
    )
    (map-set revenue-transactions
      { artwork-id: artwork-id, transaction-id: transaction-id }
      {
        amount: amount,
        payer: tx-sender,
        transaction-block: stacks-block-height,
        purpose: purpose
      }
    )
    (ok transaction-id)
  )
)

(define-public (claim-artist-revenue (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (revenue-data (get-artwork-revenue artwork-id))
      (artist (get creator artwork))
      (artist-claim-data (default-to
        { total-claimed: u0, last-claim-block: u0, claim-count: u0 }
        (map-get? artist-revenue-claims { artist: artist, artwork-id: artwork-id })))
      (total-artist-share (calculate-artist-share (get total-revenue revenue-data)))
      (already-claimed (get artist-claimed revenue-data))
      (available-amount (if (> total-artist-share already-claimed) 
                          (- total-artist-share already-claimed) 
                          u0))
    )
    (asserts! (is-eq tx-sender artist) ERR-NOT-AUTHORIZED)
    (asserts! (get minted artwork) ERR-ARTWORK-NOT-FOUND)
    (asserts! (>= available-amount MIN-REVENUE-CLAIM) ERR-NO-REVENUE-AVAILABLE)
    
    (try! (as-contract (stx-transfer? available-amount tx-sender artist)))
    (map-set artwork-revenue
      { artwork-id: artwork-id }
      (merge revenue-data { artist-claimed: (+ already-claimed available-amount) })
    )
    (map-set artist-revenue-claims
      { artist: artist, artwork-id: artwork-id }
      {
        total-claimed: (+ (get total-claimed artist-claim-data) available-amount),
        last-claim-block: stacks-block-height,
        claim-count: (+ (get claim-count artist-claim-data) u1)
      }
    )
    (ok available-amount)
  )
)

(define-public (claim-voter-revenue (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (voter-data (get-voter-share artwork-id tx-sender))
      (available-amount (calculate-voter-revenue-amount artwork-id tx-sender))
      (already-claimed (get claimed-amount voter-data))
      (claimable-amount (if (> available-amount already-claimed) 
                          (- available-amount already-claimed) 
                          u0))
    )
    (asserts! (get minted artwork) ERR-ARTWORK-NOT-FOUND)
    (asserts! (> (get vote-weight voter-data) u0) ERR-NOT-REVENUE-CONTRIBUTOR)
    (asserts! (>= claimable-amount MIN-REVENUE-CLAIM) ERR-NO-REVENUE-AVAILABLE)
    
    (try! (as-contract (stx-transfer? claimable-amount tx-sender tx-sender)))
    (map-set voter-revenue-shares
      { artwork-id: artwork-id, voter: tx-sender }
      (merge voter-data {
        claimed-amount: (+ already-claimed claimable-amount),
        last-claim-block: stacks-block-height
      })
    )
    (ok claimable-amount)
  )
)

(define-public (claim-gallery-revenue (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (revenue-data (get-artwork-revenue artwork-id))
      (total-gallery-share (calculate-gallery-share (get total-revenue revenue-data)))
      (already-claimed (get gallery-claimed revenue-data))
      (available-amount (if (> total-gallery-share already-claimed) 
                          (- total-gallery-share already-claimed) 
                          u0))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (get minted artwork) ERR-ARTWORK-NOT-FOUND)
    (asserts! (>= available-amount MIN-REVENUE-CLAIM) ERR-NO-REVENUE-AVAILABLE)
    
    (try! (as-contract (stx-transfer? available-amount tx-sender CONTRACT-OWNER)))
    (map-set artwork-revenue
      { artwork-id: artwork-id }
      (merge revenue-data { gallery-claimed: (+ already-claimed available-amount) })
    )
    (var-set total-gallery-revenue (+ (var-get total-gallery-revenue) available-amount))
    (ok available-amount)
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

(define-read-only (get-artwork-revenue-info (artwork-id uint))
  (let
    (
      (revenue-data (get-artwork-revenue artwork-id))
      (total-revenue (get total-revenue revenue-data))
    )
    {
      total-revenue: total-revenue,
      artist-share: (calculate-artist-share total-revenue),
      voter-share: (calculate-voter-share total-revenue),
      gallery-share: (calculate-gallery-share total-revenue),
      artist-claimed: (get artist-claimed revenue-data),
      voters-claimed: (get voters-claimed revenue-data),
      gallery-claimed: (get gallery-claimed revenue-data),
      transactions: (get revenue-transactions revenue-data),
      last-revenue-block: (get last-revenue-block revenue-data)
    }
  )
)

(define-read-only (get-voter-revenue-info (artwork-id uint) (voter principal))
  (let
    (
      (voter-data (get-voter-share artwork-id voter))
      (available-amount (calculate-voter-revenue-amount artwork-id voter))
    )
    {
      vote-weight: (get vote-weight voter-data),
      total-available: available-amount,
      claimed-amount: (get claimed-amount voter-data),
      unclaimed-amount: (if (> available-amount (get claimed-amount voter-data))
                          (- available-amount (get claimed-amount voter-data))
                          u0),
      last-claim-block: (get last-claim-block voter-data)
    }
  )
)

(define-read-only (get-artist-revenue-info (artist principal) (artwork-id uint))
  (let
    (
      (claim-data (default-to
        { total-claimed: u0, last-claim-block: u0, claim-count: u0 }
        (map-get? artist-revenue-claims { artist: artist, artwork-id: artwork-id })))
      (revenue-data (get-artwork-revenue artwork-id))
      (total-artist-share (calculate-artist-share (get total-revenue revenue-data)))
      (already-claimed (get artist-claimed revenue-data))
    )
    {
      total-share: total-artist-share,
      claimed-amount: (get total-claimed claim-data),
      unclaimed-amount: (if (> total-artist-share already-claimed) 
                          (- total-artist-share already-claimed) 
                          u0),
      claim-count: (get claim-count claim-data),
      last-claim-block: (get last-claim-block claim-data)
    }
  )
)

(define-read-only (get-revenue-transaction (artwork-id uint) (transaction-id uint))
  (map-get? revenue-transactions { artwork-id: artwork-id, transaction-id: transaction-id })
)

(define-read-only (get-gallery-revenue-stats)
  {
    total-gallery-revenue: (var-get total-gallery-revenue),
    artist-share-percent: ARTIST-REVENUE-SHARE,
    voter-share-percent: VOTER-REVENUE-SHARE,
    gallery-share-percent: GALLERY-REVENUE-SHARE,
    min-claim-amount: MIN-REVENUE-CLAIM
  }
)


