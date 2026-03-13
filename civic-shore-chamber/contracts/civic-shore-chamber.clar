;; CivicShore Chamber - Reputation-Weighted Governance Protocol
;; A multi-dimensional reputation-based DAO governance contract

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u103))
(define-constant ERR-PROPOSAL-EXPIRED (err u104))
(define-constant ERR-PROPOSAL-ACTIVE (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-COMMIT-PHASE-ENDED (err u107))
(define-constant ERR-REVEAL-PHASE-ENDED (err u108))
(define-constant ERR-INVALID-REVEAL (err u109))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u110))
(define-constant ERR-INVALID-PARAMS (err u111))
(define-constant ERR-PROPOSAL-NOT-ENDED (err u112))
(define-constant ERR-ALREADY-EXECUTED (err u113))

;; Reputation config
(define-constant BASE-REPUTATION u100)
(define-constant MAX-REPUTATION u10000)
(define-constant MIN-REPUTATION-TO-VOTE u10)
(define-constant MIN-REPUTATION-TO-PROPOSE u50)
(define-constant REPUTATION-SLASH-AMOUNT u20)
(define-constant DECAY-INTERVAL u1440) ;; ~10 days in blocks
(define-constant DECAY-RATE u5)        ;; 5 units per interval

;; Voting phases (in blocks)
(define-constant COMMIT-PHASE-LENGTH u144)   ;; ~1 day
(define-constant REVEAL-PHASE-LENGTH u144)   ;; ~1 day
(define-constant TIMELOCK-LENGTH u72)        ;; ~12 hours

;; Quorum and thresholds (basis points, 10000 = 100%)
(define-constant BASE-QUORUM-BPS u2000)      ;; 20% of total reputation
(define-constant PASS-THRESHOLD-BPS u5001)   ;; >50% to pass

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; Global state
(define-data-var proposal-count uint u0)
(define-data-var total-reputation uint u0)
(define-data-var member-count uint u0)

;; Member registry
(define-map members
  { address: principal }
  {
    reputation: uint,
    expertise-score: uint,   ;; 0-100, set by admin or earned
    stake-duration: uint,    ;; block height when staked
    last-active: uint,       ;; last block they participated
    total-proposals: uint,
    correct-predictions: uint,
    total-predictions: uint,
    is-active: bool
  }
)

;; Proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 80),
    description: (string-ascii 256),
    commit-end: uint,         ;; block height commit phase ends
    reveal-end: uint,         ;; block height reveal phase ends
    execute-after: uint,      ;; block height after which execution is allowed
    yes-weight: uint,
    no-weight: uint,
    abstain-weight: uint,
    total-participants: uint,
    quorum-required: uint,    ;; in reputation units
    status: (string-ascii 10), ;; "active" | "passed" | "failed" | "executed"
    executed: bool
  }
)

;; Commit-reveal: stores hashed votes
(define-map vote-commits
  { proposal-id: uint, voter: principal }
  { commit-hash: (buff 32) }
)

;; Revealed votes
(define-map vote-reveals
  { proposal-id: uint, voter: principal }
  {
    vote: (string-ascii 10),   ;; "yes" | "no" | "abstain"
    weight: uint,
    revealed: bool
  }
)

;; Reputation portability: external org attestations
(define-map external-reputation
  { address: principal, org-id: (string-ascii 40) }
  { score: uint, attested-at: uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Get member reputation, returns 0 if not found
(define-private (get-reputation (addr principal))
  (match (map-get? members { address: addr })
    member (get reputation member)
    u0
  )
)

;; Calculate voting weight using quadratic formula with reputation cap
;; weight = floor(sqrt(reputation)) capped at 100
(define-private (calc-voting-weight (reputation uint))
  (let (
    ;; Integer square root approximation
    (sqrt-rep (sqrti reputation))
    (capped (if (> sqrt-rep u100) u100 sqrt-rep))
  )
  capped)
)

;; Apply time decay to reputation based on inactivity
(define-private (apply-decay (rep uint) (last-active uint))
  (let (
    (blocks-since (- block-height last-active))
    (intervals (/ blocks-since DECAY-INTERVAL))
    (decay-amount (* intervals DECAY-RATE))
  )
  (if (>= decay-amount rep)
    u1 ;; Floor at 1 to keep membership alive
    (- rep decay-amount)
  ))
)

;; Compute dynamic quorum: base + complexity bonus
;; complexity-factor: 0 = simple, 1 = moderate, 2 = complex
(define-private (compute-quorum (complexity-factor uint))
  (let (
    (total-rep (var-get total-reputation))
    (base (* total-rep BASE-QUORUM-BPS))
    (bonus (* complexity-factor u500)) ;; +5% per complexity level
    (adjusted-bps (+ BASE-QUORUM-BPS bonus))
  )
  (/ (* total-rep adjusted-bps) u10000))
)

;; ============================================================
;; MEMBER MANAGEMENT
;; ============================================================

;; Register a new member
(define-public (register-member)
  (begin
    (asserts! (is-none (map-get? members { address: tx-sender })) ERR-ALREADY-REGISTERED)
    (map-set members
      { address: tx-sender }
      {
        reputation: BASE-REPUTATION,
        expertise-score: u0,
        stake-duration: block-height,
        last-active: block-height,
        total-proposals: u0,
        correct-predictions: u0,
        total-predictions: u0,
        is-active: true
      }
    )
    (var-set total-reputation (+ (var-get total-reputation) BASE-REPUTATION))
    (var-set member-count (+ (var-get member-count) u1))
    (ok true)
  )
)

;; Admin: set expertise score for a member (0-100)
(define-public (set-expertise-score (addr principal) (score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= score u100) ERR-INVALID-PARAMS)
    (match (map-get? members { address: addr })
      member (begin
        (map-set members { address: addr }
          (merge member { expertise-score: score })
        )
        (ok true)
      )
      ERR-NOT-REGISTERED
    )
  )
)

;; Admin: slash reputation for bad behavior
(define-public (slash-reputation (addr principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? members { address: addr })
      member (let (
        (current-rep (get reputation member))
        (new-rep (if (> current-rep REPUTATION-SLASH-AMOUNT)
                   (- current-rep REPUTATION-SLASH-AMOUNT)
                   u1))
        (diff (- current-rep new-rep))
      )
        (map-set members { address: addr }
          (merge member { reputation: new-rep })
        )
        (var-set total-reputation (- (var-get total-reputation) diff))
        (ok new-rep)
      )
      ERR-NOT-REGISTERED
    )
  )
)

;; Attest external reputation from another org
(define-public (attest-external-reputation
  (addr principal)
  (org-id (string-ascii 40))
  (score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= score u500) ERR-INVALID-PARAMS)
    (map-set external-reputation
      { address: addr, org-id: org-id }
      { score: score, attested-at: block-height }
    )
    (ok true)
  )
)

;; ============================================================
;; PROPOSAL LIFECYCLE
;; ============================================================

;; Create a new proposal
(define-public (create-proposal
  (title (string-ascii 80))
  (description (string-ascii 256))
  (complexity-factor uint))
  (let (
    (proposal-id (+ (var-get proposal-count) u1))
    (member (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (decayed-rep (apply-decay (get reputation member) (get last-active member)))
  )
    (asserts! (get is-active member) ERR-NOT-AUTHORIZED)
    (asserts! (>= decayed-rep MIN-REPUTATION-TO-PROPOSE) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (<= complexity-factor u2) ERR-INVALID-PARAMS)

    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        commit-end: (+ block-height COMMIT-PHASE-LENGTH),
        reveal-end: (+ block-height COMMIT-PHASE-LENGTH REVEAL-PHASE-LENGTH),
        execute-after: (+ block-height COMMIT-PHASE-LENGTH REVEAL-PHASE-LENGTH TIMELOCK-LENGTH),
        yes-weight: u0,
        no-weight: u0,
        abstain-weight: u0,
        total-participants: u0,
        quorum-required: (compute-quorum complexity-factor),
        status: "active",
        executed: false
      }
    )

    ;; Update proposer stats and rep
    (map-set members { address: tx-sender }
      (merge member {
        reputation: decayed-rep,
        last-active: block-height,
        total-proposals: (+ (get total-proposals member) u1)
      })
    )

    (var-set proposal-count proposal-id)
    (ok proposal-id)
  )
)

;; ============================================================
;; COMMIT-REVEAL VOTING
;; ============================================================

;; Phase 1: Commit a hashed vote
;; commit-hash = sha256(concat(vote-string, salt))
;; where vote-string is "yes", "no", or "abstain"
(define-public (commit-vote (proposal-id uint) (commit-hash (buff 32)))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (member (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (decayed-rep (apply-decay (get reputation member) (get last-active member)))
  )
    (asserts! (is-none (map-get? vote-commits { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-VOTED)
    (asserts! (<= block-height (get commit-end proposal)) ERR-COMMIT-PHASE-ENDED)
    (asserts! (is-eq (get status proposal) "active") ERR-PROPOSAL-EXPIRED)
    (asserts! (>= decayed-rep MIN-REPUTATION-TO-VOTE) ERR-INSUFFICIENT-REPUTATION)

    (map-set vote-commits
      { proposal-id: proposal-id, voter: tx-sender }
      { commit-hash: commit-hash }
    )

    ;; Apply decay update to member
    (map-set members { address: tx-sender }
      (merge member {
        reputation: decayed-rep,
        last-active: block-height
      })
    )

    (ok true)
  )
)

;; Phase 2: Reveal vote with original vote + salt
;; vote must be "yes", "no", or "abstain"
;; The contract verifies sha256(concat(vote-bytes, salt)) == commit-hash
(define-public (reveal-vote
  (proposal-id uint)
  (vote (string-ascii 10))
  (salt (buff 32)))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (commit (unwrap! (map-get? vote-commits { proposal-id: proposal-id, voter: tx-sender })
                     ERR-NOT-REGISTERED))
    (member (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (rep (get reputation member))
    (weight (calc-voting-weight rep))
    ;; Reconstruct hash from revealed data
    (vote-bytes (unwrap! (to-consensus-buff? vote) ERR-INVALID-PARAMS))
    (reconstructed-hash (sha256 (concat vote-bytes salt)))
  )
    (asserts! (> block-height (get commit-end proposal)) ERR-COMMIT-PHASE-ENDED)
    (asserts! (<= block-height (get reveal-end proposal)) ERR-REVEAL-PHASE-ENDED)
    (asserts! (is-none (map-get? vote-reveals { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-VOTED)
    ;; Verify hash matches commitment
    (asserts! (is-eq reconstructed-hash (get commit-hash commit)) ERR-INVALID-REVEAL)
    (asserts!
      (or (is-eq vote "yes") (is-eq vote "no") (is-eq vote "abstain"))
      ERR-INVALID-PARAMS
    )

    ;; Record the reveal
    (map-set vote-reveals
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote, weight: weight, revealed: true }
    )

    ;; Tally into proposal
    (if (is-eq vote "yes")
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal {
          yes-weight: (+ (get yes-weight proposal) weight),
          total-participants: (+ (get total-participants proposal) u1)
        })
      )
      (if (is-eq vote "no")
        (map-set proposals { proposal-id: proposal-id }
          (merge proposal {
            no-weight: (+ (get no-weight proposal) weight),
            total-participants: (+ (get total-participants proposal) u1)
          })
        )
        ;; abstain
        (map-set proposals { proposal-id: proposal-id }
          (merge proposal {
            abstain-weight: (+ (get abstain-weight proposal) weight),
            total-participants: (+ (get total-participants proposal) u1)
          })
        )
      )
    )

    (ok weight)
  )
)

;; ============================================================
;; FINALIZATION & EXECUTION
;; ============================================================

;; Finalize proposal after reveal phase ends
(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (total-votes (+ (get yes-weight proposal) (get no-weight proposal) (get abstain-weight proposal)))
    (passed (and
              (>= total-votes (get quorum-required proposal))
              (> (* (get yes-weight proposal) u10000)
                 (* total-votes PASS-THRESHOLD-BPS))))
  )
    (asserts! (> block-height (get reveal-end proposal)) ERR-PROPOSAL-NOT-ENDED)
    (asserts! (is-eq (get status proposal) "active") ERR-PROPOSAL-EXPIRED)

    (map-set proposals { proposal-id: proposal-id }
      (merge proposal {
        status: (if passed "passed" "failed")
      })
    )

    (ok passed)
  )
)

;; Execute a passed proposal (after timelock)
;; In production this would trigger on-chain actions via trait calls.
;; Here we mark it executed and reward the proposer.
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (proposer-member (unwrap! (map-get? members { address: (get proposer proposal) })
                              ERR-NOT-REGISTERED))
  )
    (asserts! (is-eq (get status proposal) "passed") ERR-PROPOSAL-NOT-FOUND)
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)
    (asserts! (>= block-height (get execute-after proposal)) ERR-PROPOSAL-ACTIVE)

    ;; Mark executed
    (map-set proposals { proposal-id: proposal-id }
      (merge proposal { executed: true, status: "executed" })
    )

    ;; Reward proposer with reputation bonus (capped at MAX)
    (let (
      (raw-rep (+ (get reputation proposer-member) u10))
      (new-rep (if (> raw-rep MAX-REPUTATION) MAX-REPUTATION raw-rep))
    )
      (map-set members { address: (get proposer proposal) }
        (merge proposer-member { reputation: new-rep })
      )
    )

    (ok true)
  )
)

;; ============================================================
;; READ-ONLY VIEWS
;; ============================================================

(define-read-only (get-member (addr principal))
  (map-get? members { address: addr })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote-commit (proposal-id uint) (voter principal))
  (map-get? vote-commits { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-vote-reveal (proposal-id uint) (voter principal))
  (map-get? vote-reveals { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-voting-weight (addr principal))
  (let ((rep (get-reputation addr)))
    (calc-voting-weight rep)
  )
)

(define-read-only (get-protocol-stats)
  {
    total-proposals: (var-get proposal-count),
    total-reputation: (var-get total-reputation),
    member-count: (var-get member-count)
  }
)

(define-read-only (get-external-reputation (addr principal) (org-id (string-ascii 40)))
  (map-get? external-reputation { address: addr, org-id: org-id })
)

;; Check if a proposal has met quorum
(define-read-only (has-quorum (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal (let (
      (total-votes (+ (get yes-weight proposal)
                      (get no-weight proposal)
                      (get abstain-weight proposal)))
    )
      (>= total-votes (get quorum-required proposal))
    )
    false
  )
)
