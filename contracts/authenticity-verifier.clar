;; title: authenticity-verifier
;; summary: Cryptographic authenticity verification system for artwork submissions

(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-ARTWORK-NOT-FOUND (err u301))
(define-constant ERR-VERIFICATION-EXISTS (err u302))
(define-constant ERR-INVALID-SIGNATURE (err u303))
(define-constant ERR-VERIFICATION-EXPIRED (err u304))
(define-constant ERR-INSUFFICIENT-STAKE (err u305))
(define-constant ERR-VERIFIER-NOT-APPROVED (err u306))

(define-data-var next-verification-id uint u1)
(define-data-var verification-stake-amount uint u100000) ;; 0.1 STX
(define-data-var verification-validity-period uint u1008000) ;; ~700 days

;; Artwork authenticity proofs
(define-map authenticity-proofs
  { artwork-id: uint }
  {
    artist: principal,
    content-hash: (buff 32),
    timestamp-hash: (buff 32),
    metadata-signature: (buff 65),
    external-verification-url: (optional (string-ascii 256)),
    verification-score: uint,
    stake-amount: uint,
    verification-date: uint,
    expires-at: uint,
    verified-by: (list 5 principal)
  }
)

;; Approved verification authorities
(define-map verification-authorities
  { verifier: principal }
  {
    approved: bool,
    reputation-score: uint,
    verifications-completed: uint,
    stake-deposited: uint,
    approval-date: uint
  }
)

;; Individual verification records
(define-map verification-records
  { verification-id: uint }
  {
    artwork-id: uint,
    verifier: principal,
    verification-type: uint, ;; 1=signature, 2=metadata, 3=external
    verification-data: (buff 256),
    confidence-level: uint, ;; 1-100 
    submission-date: uint,
    status: uint ;; 0=pending, 1=approved, 2=rejected
  }
)

;; Challenge disputes for authenticity claims
(define-map authenticity-challenges
  { challenge-id: uint, artwork-id: uint }
  {
    challenger: principal,
    challenge-type: uint,
    evidence-data: (buff 256),
    stake-amount: uint,
    challenge-date: uint,
    resolution-status: uint,
    votes-for: uint,
    votes-against: uint
  }
)

;; Submit cryptographic proof of artwork authenticity
(define-public (submit-authenticity-proof 
  (artwork-id uint)
  (content-hash (buff 32))
  (timestamp-hash (buff 32))
  (metadata-signature (buff 65))
  (external-verification-url (optional (string-ascii 256))))
  (let
    (
      (artwork (contract-call? .Curata get-artwork artwork-id))
      (stake-amount (var-get verification-stake-amount))
      (expires-at (+ stacks-block-height (var-get verification-validity-period)))
    )
    
    ;; Validate artwork exists and caller is the creator
    (asserts! (is-some artwork) ERR-ARTWORK-NOT-FOUND)
    (asserts! (is-eq tx-sender (get creator (unwrap-panic artwork))) ERR-NOT-AUTHORIZED)
    
    ;; Check no existing verification
    (asserts! (is-none (map-get? authenticity-proofs { artwork-id: artwork-id })) ERR-VERIFICATION-EXISTS)
    
    ;; Require stake deposit
    (asserts! (>= (stx-get-balance tx-sender) stake-amount) ERR-INSUFFICIENT-STAKE)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Store authenticity proof
    (map-set authenticity-proofs
      { artwork-id: artwork-id }
      {
        artist: tx-sender,
        content-hash: content-hash,
        timestamp-hash: timestamp-hash,
        metadata-signature: metadata-signature,
        external-verification-url: external-verification-url,
        verification-score: u0,
        stake-amount: stake-amount,
        verification-date: stacks-block-height,
        expires-at: expires-at,
        verified-by: (list)
      })
    
    (ok artwork-id)
  )
)

;; Add external verification by approved authority
(define-public (add-verification 
  (artwork-id uint)
  (verification-type uint)
  (verification-data (buff 256))
  (confidence-level uint))
  (let
    (
      (verification-id (var-get next-verification-id))
      (proof-data (unwrap! (map-get? authenticity-proofs { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (verifier-data (unwrap! (map-get? verification-authorities { verifier: tx-sender }) ERR-VERIFIER-NOT-APPROVED))
    )
    
    ;; Validate verifier is approved
    (asserts! (get approved verifier-data) ERR-VERIFIER-NOT-APPROVED)
    
    ;; Validate confidence level
    (asserts! (and (>= confidence-level u1) (<= confidence-level u100)) ERR-INVALID-SIGNATURE)
    
    ;; Check verification hasn't expired
    (asserts! (< stacks-block-height (get expires-at proof-data)) ERR-VERIFICATION-EXPIRED)
    
    ;; Store verification record
    (map-set verification-records
      { verification-id: verification-id }
      {
        artwork-id: artwork-id,
        verifier: tx-sender,
        verification-type: verification-type,
        verification-data: verification-data,
        confidence-level: confidence-level,
        submission-date: stacks-block-height,
        status: u1
      })
    
    ;; Update proof with new verification
    (let
      (
        (current-verifiers (get verified-by proof-data))
        (new-verifiers (if (< (len current-verifiers) u5)
                         (unwrap-panic (as-max-len? (append current-verifiers tx-sender) u5))
                         current-verifiers))
        (new-score (+ (get verification-score proof-data) confidence-level))
      )
      
      (map-set authenticity-proofs
        { artwork-id: artwork-id }
        (merge proof-data {
          verification-score: new-score,
          verified-by: new-verifiers
        }))
      
      ;; Update verifier reputation
      (map-set verification-authorities
        { verifier: tx-sender }
        (merge verifier-data {
          reputation-score: (+ (get reputation-score verifier-data) u10),
          verifications-completed: (+ (get verifications-completed verifier-data) u1)
        }))
    )
    
    (var-set next-verification-id (+ verification-id u1))
    (ok verification-id)
  )
)

;; Register as verification authority (requires contract owner approval)
(define-public (apply-as-verifier (stake-deposit uint))
  (let
    (
      (min-stake (var-get verification-stake-amount))
    )
    
    ;; Validate stake amount
    (asserts! (>= stake-deposit (* min-stake u10)) ERR-INSUFFICIENT-STAKE)
    (asserts! (>= (stx-get-balance tx-sender) stake-deposit) ERR-INSUFFICIENT-STAKE)
    
    ;; Transfer stake
    (try! (stx-transfer? stake-deposit tx-sender (as-contract tx-sender)))
    
    ;; Register verifier (pending approval)
    (map-set verification-authorities
      { verifier: tx-sender }
      {
        approved: false,
        reputation-score: u0,
        verifications-completed: u0,
        stake-deposited: stake-deposit,
        approval-date: u0
      })
    
    (ok true)
  )
)

;; Approve verifier application (contract owner only)
(define-public (approve-verifier (verifier principal))
  (let
    (
      (verifier-data (unwrap! (map-get? verification-authorities { verifier: verifier }) ERR-VERIFIER-NOT-APPROVED))
    )
    
    ;; Only contract owner can approve
    (asserts! (is-eq tx-sender (contract-call? .Curata get-contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Approve verifier
    (map-set verification-authorities
      { verifier: verifier }
      (merge verifier-data {
        approved: true,
        approval-date: stacks-block-height
      }))
    
    (ok true)
  )
)

;; Challenge artwork authenticity
(define-public (challenge-authenticity 
  (artwork-id uint)
  (challenge-type uint)
  (evidence-data (buff 256)))
  (let
    (
      (challenge-id (var-get next-verification-id))
      (proof-data (unwrap! (map-get? authenticity-proofs { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
      (challenge-stake (* (get stake-amount proof-data) u2))
    )
    
    ;; Require double stake to challenge
    (asserts! (>= (stx-get-balance tx-sender) challenge-stake) ERR-INSUFFICIENT-STAKE)
    (try! (stx-transfer? challenge-stake tx-sender (as-contract tx-sender)))
    
    ;; Store challenge
    (map-set authenticity-challenges
      { challenge-id: challenge-id, artwork-id: artwork-id }
      {
        challenger: tx-sender,
        challenge-type: challenge-type,
        evidence-data: evidence-data,
        stake-amount: challenge-stake,
        challenge-date: stacks-block-height,
        resolution-status: u0,
        votes-for: u0,
        votes-against: u0
      })
    
    (var-set next-verification-id (+ challenge-id u1))
    (ok challenge-id)
  )
)

;; Read-only functions
(define-read-only (get-authenticity-proof (artwork-id uint))
  (map-get? authenticity-proofs { artwork-id: artwork-id })
)

(define-read-only (get-verification-record (verification-id uint))
  (map-get? verification-records { verification-id: verification-id })
)

(define-read-only (get-verifier-info (verifier principal))
  (map-get? verification-authorities { verifier: verifier })
)

(define-read-only (get-authenticity-challenge (challenge-id uint) (artwork-id uint))
  (map-get? authenticity-challenges { challenge-id: challenge-id, artwork-id: artwork-id })
)

(define-read-only (calculate-authenticity-score (artwork-id uint))
  (let
    (
      (proof-data (map-get? authenticity-proofs { artwork-id: artwork-id }))
    )
    (match proof-data
      data (let
        (
          (base-score (get verification-score data))
          (verifier-count (len (get verified-by data)))
          (time-bonus (if (> (- stacks-block-height (get verification-date data)) u144000) u0 u20))
          (stake-bonus (/ (get stake-amount data) u10000))
        )
        (ok (+ base-score (* verifier-count u15) time-bonus stake-bonus)))
      (ok u0)
    )
  )
)
