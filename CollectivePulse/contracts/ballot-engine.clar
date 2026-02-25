;; ========================
;; CONSTANTS
;; ========================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u103))
(define-constant ERR-VOTING-CLOSED (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-PROPOSAL-STILL-ACTIVE (err u106))
(define-constant ERR-INVALID-INPUT (err u107))

(define-constant VOTING-PERIOD u1440)   ;; ~10 days in blocks
(define-constant QUORUM-THRESHOLD u3)   ;; minimum yes-votes to pass

;; ========================
;; DATA MAPS & VARS
;; ========================

(define-data-var proposal-count uint u0)

(define-map members
  { address: principal }
  { weight: uint, joined-at: uint }
)

(define-map proposals
  { id: uint }
  {
    proposer: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    yes-votes: uint,
    no-votes: uint,
    start-block: uint,
    end-block: uint,
    executed: bool,
    passed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool }
)

;; ========================
;; PRIVATE HELPERS
;; ========================

(define-private (is-member (addr principal))
  (is-some (map-get? members { address: addr }))
)

(define-private (get-weight (addr principal))
  (default-to u1
    (get weight (map-get? members { address: addr }))
  )
)

(define-private (proposal-active (id uint))
  (match (map-get? proposals { id: id })
    proposal (and
      (>= stacks-block-height (get start-block proposal))
      (<= stacks-block-height (get end-block proposal))
      (not (get executed proposal))
    )
    false
  )
)

;; ========================
;; ADMIN FUNCTIONS
;; ========================

(define-public (add-member (addr principal) (weight uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-member addr)) ERR-ALREADY-MEMBER)
    (asserts! (and (>= weight u1) (<= weight u10)) ERR-INVALID-INPUT)
    (ok (map-set members
      { address: addr }
      { weight: weight, joined-at: stacks-block-height }
    ))
  )
)

(define-public (remove-member (addr principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-member addr) ERR-NOT-MEMBER)
    (ok (map-delete members { address: addr }))
  )
)

;; ========================
;; PROPOSAL FUNCTIONS
;; ========================

(define-public (create-proposal
    (title (string-ascii 64))
    (description (string-ascii 256))
  )
  (let (
    (id (+ (var-get proposal-count) u1))
  )
    (asserts! (is-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (map-set proposals
      { id: id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        yes-votes: u0,
        no-votes: u0,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height VOTING-PERIOD),
        executed: false,
        passed: false
      }
    )
    (var-set proposal-count id)
    (ok id)
  )
)

(define-public (cast-vote (proposal-id uint) (vote bool))
  (let (
    (proposal (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (weight (get-weight tx-sender))
  )
    (asserts! (is-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (proposal-active proposal-id) ERR-VOTING-CLOSED)
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote }
    )
    (if vote
      (map-set proposals { id: proposal-id }
        (merge proposal { yes-votes: (+ (get yes-votes proposal) weight) })
      )
      (map-set proposals { id: proposal-id }
        (merge proposal { no-votes: (+ (get no-votes proposal) weight) })
      )
    )
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (> stacks-block-height (get end-block proposal)) ERR-PROPOSAL-STILL-ACTIVE)
    (asserts! (not (get executed proposal)) ERR-VOTING-CLOSED)
    (let (
      (did-pass (and
        (> (get yes-votes proposal) (get no-votes proposal))
        (>= (get yes-votes proposal) QUORUM-THRESHOLD)
      ))
    )
      (map-set proposals { id: proposal-id }
        (merge proposal { executed: true, passed: did-pass })
      )
      (ok did-pass)
    )
  )
)

;; ========================
;; READ-ONLY FUNCTIONS
;; ========================

(define-read-only (get-proposal (id uint))
  (map-get? proposals { id: id })
)

(define-read-only (get-member (addr principal))
  (map-get? members { address: addr })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-proposal-count)
  (var-get proposal-count)
)

(define-read-only (get-voting-status (proposal-id uint))
  (proposal-active proposal-id)
)