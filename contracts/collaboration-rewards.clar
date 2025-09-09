
;; collaboration-rewards
;; Researcher collaboration incentives and rewards system
;; Manages contribution tracking, peer reviews, and merit-based rewards

;; constants
(define-constant ERR_UNAUTHORIZED (err u10001))
(define-constant ERR_INSUFFICIENT_BALANCE (err u10002))
(define-constant ERR_INVALID_AMOUNT (err u10003))
(define-constant ERR_REWARD_NOT_FOUND (err u10004))
(define-constant ERR_ALREADY_CLAIMED (err u10005))
(define-constant ERR_NOT_ELIGIBLE (err u10006))
(define-constant ERR_INVALID_REVIEWER (err u10007))

(define-constant REWARD_TYPE_COLLABORATION u0)
(define-constant REWARD_TYPE_DATA_SHARING u1)
(define-constant REWARD_TYPE_PEER_REVIEW u2)
(define-constant REWARD_TYPE_PUBLICATION u3)

(define-constant MIN_REWARD u1000)      ;; 0.001 STX
(define-constant MAX_REWARD u10000000)  ;; 10 STX
(define-constant REVIEW_REWARD u100000) ;; 0.1 STX

;; data vars
(define-data-var reward-pool uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var next-reward-id uint u1)

;; researcher contributions
(define-map contributions
  { researcher: principal }
  {
    total-score: uint,
    collaboration-points: uint,
    data-sharing-points: uint,
    review-points: uint,
    publication-points: uint,
    last-activity: uint,
    rewards-earned: uint
  }
)

;; reward proposals
(define-map reward-proposals
  { reward-id: uint }
  {
    recipient: principal,
    proposer: principal,
    reward-type: uint,
    amount: uint,
    justification: (string-ascii 128),
    project-id: (optional uint),
    proposed-block: uint,
    approved: bool,
    claimed: bool,
    approver: (optional principal)
  }
)

;; peer reviews
(define-map peer-reviews
  { reviewer: principal, project-id: uint }
  {
    review-score: uint,
    comments: (string-ascii 256),
    submitted-block: uint,
    verified: bool,
    reward-claimed: bool
  }
)

;; collaboration records
(define-map collaborations
  { project-id: uint, collaborator: principal }
  {
    contribution-type: (string-ascii 32),
    contribution-value: uint,
    evaluation-score: uint,
    recorded-block: uint,
    verified-by: (optional principal)
  }
)

;; reward distribution history
(define-map reward-history
  { recipient: principal }
  {
    total-received: uint,
    last-reward-block: uint,
    reward-count: uint
  }
)

;; leaderboard (top performers)
(define-map leaderboard
  { rank: uint }
  {
    researcher: (optional principal),
    score: uint,
    last-updated: uint
  }
)

;; private functions
(define-private (calculate-reward-amount (contribution-type uint) (base-score uint))
  (let (
    (multiplier (if (is-eq contribution-type REWARD_TYPE_PUBLICATION) u3
      (if (is-eq contribution-type REWARD_TYPE_DATA_SHARING) u2 u1)
    ))
    (reward (* base-score multiplier u1000))
  )
  (if (> reward MAX_REWARD) MAX_REWARD
    (if (< reward MIN_REWARD) MIN_REWARD reward)
  )
  )
)

(define-private (update-contribution-score (researcher principal) (points uint) (contribution-type uint))
  (let (
    (current (default-to
      { total-score: u0, collaboration-points: u0, data-sharing-points: u0, review-points: u0, publication-points: u0, last-activity: u0, rewards-earned: u0 }
      (map-get? contributions { researcher: researcher })
    ))
  )
  (map-set contributions
    { researcher: researcher }
    (merge current {
      total-score: (+ (get total-score current) points),
      collaboration-points: (if (is-eq contribution-type REWARD_TYPE_COLLABORATION) (+ (get collaboration-points current) points) (get collaboration-points current)),
      data-sharing-points: (if (is-eq contribution-type REWARD_TYPE_DATA_SHARING) (+ (get data-sharing-points current) points) (get data-sharing-points current)),
      review-points: (if (is-eq contribution-type REWARD_TYPE_PEER_REVIEW) (+ (get review-points current) points) (get review-points current)),
      publication-points: (if (is-eq contribution-type REWARD_TYPE_PUBLICATION) (+ (get publication-points current) points) (get publication-points current)),
      last-activity: block-height
    })
  )
  true
  )
)

;; public functions
(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set reward-pool (+ (var-get reward-pool) amount))
    (ok true)
  )
)

(define-public (propose-reward (recipient principal) (reward-type uint) (amount uint) (justification (string-ascii 128)) (project-id (optional uint)))
  (let (
    (reward-id (var-get next-reward-id))
    (proposer tx-sender)
  )
  (asserts! (>= amount MIN_REWARD) ERR_INVALID_AMOUNT)
  (asserts! (<= amount MAX_REWARD) ERR_INVALID_AMOUNT)
  (asserts! (<= reward-type REWARD_TYPE_PUBLICATION) ERR_INVALID_AMOUNT)
  (asserts! (> (len justification) u0) ERR_INVALID_AMOUNT)
  
  (map-set reward-proposals
    { reward-id: reward-id }
    {
      recipient: recipient,
      proposer: proposer,
      reward-type: reward-type,
      amount: amount,
      justification: justification,
      project-id: project-id,
      proposed-block: block-height,
      approved: false,
      claimed: false,
      approver: none
    }
  )
  
  (var-set next-reward-id (+ reward-id u1))
  (ok reward-id)
  )
)

(define-public (approve-reward (reward-id uint))
  (let (
    (proposal (unwrap! (map-get? reward-proposals { reward-id: reward-id }) ERR_REWARD_NOT_FOUND))
  )
  ;; For simplicity, any user can approve (in production, limit to admins/committee)
  (asserts! (not (get approved proposal)) ERR_ALREADY_CLAIMED)
  (asserts! (>= (var-get reward-pool) (get amount proposal)) ERR_INSUFFICIENT_BALANCE)
  
  (map-set reward-proposals
    { reward-id: reward-id }
    (merge proposal { approved: true, approver: (some tx-sender) })
  )
  
  (ok true)
  )
)

(define-public (claim-reward (reward-id uint))
  (let (
    (proposal (unwrap! (map-get? reward-proposals { reward-id: reward-id }) ERR_REWARD_NOT_FOUND))
    (recipient (get recipient proposal))
    (amount (get amount proposal))
  )
  (asserts! (is-eq tx-sender recipient) ERR_UNAUTHORIZED)
  (asserts! (get approved proposal) ERR_NOT_ELIGIBLE)
  (asserts! (not (get claimed proposal)) ERR_ALREADY_CLAIMED)
  (asserts! (>= (var-get reward-pool) amount) ERR_INSUFFICIENT_BALANCE)
  
  (try! (as-contract (stx-transfer? amount tx-sender recipient)))
  
  (map-set reward-proposals
    { reward-id: reward-id }
    (merge proposal { claimed: true })
  )
  
  (update-contribution-score recipient (/ amount u1000) (get reward-type proposal))
  
  ;; Update reward history
  (let (
    (history (default-to { total-received: u0, last-reward-block: u0, reward-count: u0 }
      (map-get? reward-history { recipient: recipient })
    ))
  )
  (map-set reward-history
    { recipient: recipient }
    {
      total-received: (+ (get total-received history) amount),
      last-reward-block: block-height,
      reward-count: (+ (get reward-count history) u1)
    }
  )
  )
  
  (var-set reward-pool (- (var-get reward-pool) amount))
  (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) amount))
  
  (ok true)
  )
)

(define-public (submit-peer-review (project-id uint) (review-score uint) (comments (string-ascii 256)))
  (let (
    (reviewer tx-sender)
  )
  (asserts! (and (>= review-score u1) (<= review-score u10)) ERR_INVALID_AMOUNT)
  (asserts! (> (len comments) u0) ERR_INVALID_AMOUNT)
  
  (map-set peer-reviews
    { reviewer: reviewer, project-id: project-id }
    {
      review-score: review-score,
      comments: comments,
      submitted-block: block-height,
      verified: false,
      reward-claimed: false
    }
  )
  
  (update-contribution-score reviewer u10 REWARD_TYPE_PEER_REVIEW)
  (ok true)
  )
)

(define-public (claim-review-reward (project-id uint))
  (let (
    (reviewer tx-sender)
    (review (unwrap! (map-get? peer-reviews { reviewer: reviewer, project-id: project-id }) ERR_REWARD_NOT_FOUND))
  )
  (asserts! (not (get reward-claimed review)) ERR_ALREADY_CLAIMED)
  (asserts! (>= (var-get reward-pool) REVIEW_REWARD) ERR_INSUFFICIENT_BALANCE)
  
  (try! (as-contract (stx-transfer? REVIEW_REWARD tx-sender reviewer)))
  
  (map-set peer-reviews
    { reviewer: reviewer, project-id: project-id }
    (merge review { reward-claimed: true })
  )
  
  (var-set reward-pool (- (var-get reward-pool) REVIEW_REWARD))
  (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) REVIEW_REWARD))
  
  (ok true)
  )
)

(define-public (record-collaboration (project-id uint) (collaborator principal) (contribution-type (string-ascii 32)) (contribution-value uint))
  (begin
    (map-set collaborations
      { project-id: project-id, collaborator: collaborator }
      {
        contribution-type: contribution-type,
        contribution-value: contribution-value,
        evaluation-score: u0,
        recorded-block: block-height,
        verified-by: (some tx-sender)
      }
    )
    
    (update-contribution-score collaborator (/ contribution-value u100) REWARD_TYPE_COLLABORATION)
    (ok true)
  )
)

;; read-only functions
(define-read-only (get-contribution-score (researcher principal))
  (map-get? contributions { researcher: researcher })
)

(define-read-only (get-reward-proposal (reward-id uint))
  (map-get? reward-proposals { reward-id: reward-id })
)

(define-read-only (get-peer-review (reviewer principal) (project-id uint))
  (map-get? peer-reviews { reviewer: reviewer, project-id: project-id })
)

(define-read-only (get-collaboration (project-id uint) (collaborator principal))
  (map-get? collaborations { project-id: project-id, collaborator: collaborator })
)

(define-read-only (get-reward-history (recipient principal))
  (map-get? reward-history { recipient: recipient })
)

(define-read-only (get-reward-pool-stats)
  {
    reward-pool: (var-get reward-pool),
    total-rewards-distributed: (var-get total-rewards-distributed),
    next-reward-id: (var-get next-reward-id)
  }
)

(define-read-only (calculate-expected-reward (contribution-type uint) (base-score uint))
  (calculate-reward-amount contribution-type base-score)
)

