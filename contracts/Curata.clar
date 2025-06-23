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

(define-constant VOTING-PERIOD u1008)
(define-constant MIN-VOTES-TO-MINT u10)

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

(define-non-fungible-token curated-artwork uint)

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
    )
    (asserts! (< current-block voting-deadline) ERR-VOTING-ENDED)
    (asserts! (is-none (map-get? votes { artwork-id: artwork-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    
    (map-set votes
      { artwork-id: artwork-id, voter: tx-sender }
      { voted: true }
    )
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { votes: (+ (get votes artwork) u1) })
    )
    (ok true)
  )
)

(define-public (mint-artwork (artwork-id uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (current-block stacks-block-height)
      (voting-deadline (+ (get submission-block artwork) VOTING-PERIOD))
    )
    (asserts! (>= current-block voting-deadline) ERR-VOTING-ENDED)
    (asserts! (>= (get votes artwork) MIN-VOTES-TO-MINT) ERR-INSUFFICIENT-VOTES)
    (asserts! (not (get minted artwork)) ERR-ALREADY-MINTED)
    
    (try! (nft-mint? curated-artwork artwork-id (get creator artwork)))
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { minted: true })
    )
    (ok true)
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