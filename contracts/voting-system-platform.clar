;; Token-Based Voting System
;; Comprehensive governance contract with weighted voting and proposal categories

;; Import governance token trait
(use-trait ft-trait 'SP3FBR2AGK5H9QBDH3EEN6DF8EK8JY7RX8QJ5SVTE.sip-010-trait-ft-standard.sip-010-trait)

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant GOVERNANCE_TOKEN .governance-token)

;; Error codes
(define-constant ERR_OWNER_ONLY (err u200))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u201))
(define-constant ERR_PROPOSAL_EXPIRED (err u202))
(define-constant ERR_PROPOSAL_NOT_ACTIVE (err u203))
(define-constant ERR_ALREADY_VOTED (err u204))
(define-constant ERR_INSUFFICIENT_TOKENS (err u205))
(define-constant ERR_INVALID_VOTE (err u206))
(define-constant ERR_PROPOSAL_NOT_ENDED (err u207))
(define-constant ERR_INVALID_CATEGORY (err u208))
(define-constant ERR_INVALID_DURATION (err u209))

;; Data variables
(define-data-var proposal-counter uint u0)
(define-data-var min-proposal-threshold uint u1000000) ;; 1 token with 6 decimals
(define-data-var voting-duration uint u1440) ;; Default 1440 blocks (~10 days)

;; Proposal categories
(define-constant CATEGORY_GENERAL u1)
(define-constant CATEGORY_TREASURY u2)
(define-constant CATEGORY_PROTOCOL u3)
(define-constant CATEGORY_GOVERNANCE u4)

;; Proposal status
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_PASSED u2)
(define-constant STATUS_REJECTED u3)
(define-constant STATUS_EXPIRED u4)

;; Data structures
(define-map proposals uint {
    id: uint,
    proposer: principal,
    title: (string-utf8 100),
    description: (string-utf8 500),
    category: uint,
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    total-votes: uint,
    status: uint,
    executed: bool
})

(define-map votes {proposal-id: uint, voter: principal} {
    vote: bool, ;; true for yes, false for no
    weight: uint,
    block-height: uint
})

(define-map voter-participation principal uint) ;; Track total votes cast by user

;; Governance parameters
(define-map governance-params (string-ascii 20) uint)

;; Events (using print for logging)
(define-private (log-proposal-created (proposal-id uint) (proposer principal) (category uint))
    (print {
        event: "proposal-created",
        proposal-id: proposal-id,
        proposer: proposer,
        category: category,
        block-height: stacks-block-height
    })
)

(define-private (log-vote-cast (proposal-id uint) (voter principal) (vote bool) (weight uint))
    (print {
        event: "vote-cast",
        proposal-id: proposal-id,
        voter: voter,
        vote: vote,
        weight: weight,
        block-height: stacks-block-height
    })
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-proposal-counter)
    (var-get proposal-counter)
)

(define-read-only (get-voting-power (user principal))
    (unwrap-panic (contract-call? GOVERNANCE_TOKEN get-balance user))
)

(define-read-only (get-min-proposal-threshold)
    (var-get min-proposal-threshold)
)

(define-read-only (get-voting-duration)
    (var-get voting-duration)
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
    (is-some (map-get? votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (get-proposal-status (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (let (
            (current-block stacks-block-height)
            (end-block (get end-block proposal))
            (yes-votes (get yes-votes proposal))
            (no-votes (get no-votes proposal))
        )
        (if (> current-block end-block)
            (if (> yes-votes no-votes) STATUS_PASSED STATUS_REJECTED)
            STATUS_ACTIVE
        ))
        u0
    )
)

(define-read-only (is-valid-category (category uint))
    (or
        (is-eq category CATEGORY_GENERAL)
        (or (is-eq category CATEGORY_TREASURY)
        (or (is-eq category CATEGORY_PROTOCOL)
            (is-eq category CATEGORY_GOVERNANCE)))
    )
)

;; Governance parameter management
(define-public (set-governance-param (param (string-ascii 20)) (value uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (ok (map-set governance-params param value))
    )
)

(define-read-only (get-governance-param (param (string-ascii 20)))
    (map-get? governance-params param)
)

;; Proposal creation
(define-public (create-proposal
    (title (string-utf8 100))
    (description (string-utf8 500))
    (category uint)
    (duration-blocks uint))
    (let (
        (proposer-balance (unwrap-panic (contract-call? GOVERNANCE_TOKEN get-balance tx-sender)))
        (proposal-id (+ (var-get proposal-counter) u1))
        (start-block stacks-block-height)
        (end-block (+ start-block (if (> duration-blocks u0) duration-blocks (var-get voting-duration))))
    )
    (asserts! (>= proposer-balance (var-get min-proposal-threshold)) ERR_INSUFFICIENT_TOKENS)
    (asserts! (is-valid-category category) ERR_INVALID_CATEGORY)
    (asserts! (and (> duration-blocks u0) (<= duration-blocks u10080)) ERR_INVALID_DURATION) ;; Max 70 days

    (map-set proposals proposal-id {
        id: proposal-id,
        proposer: tx-sender,
        title: title,
        description: description,
        category: category,
        start-block: start-block,
        end-block: end-block,
        yes-votes: u0,
        no-votes: u0,
        total-votes: u0,
        status: STATUS_ACTIVE,
        executed: false
    })

    (var-set proposal-counter proposal-id)
    (log-proposal-created proposal-id tx-sender category)
    (ok proposal-id)
    )
)

;; Voting function with weighted voting
(define-public (cast-vote (proposal-id uint) (vote bool))
    (let (
        (voter-balance (unwrap-panic (contract-call? GOVERNANCE_TOKEN get-balance tx-sender)))
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (current-block stacks-block-height)
        (end-block (get end-block proposal))
        (current-yes-votes (get yes-votes proposal))
        (current-no-votes (get no-votes proposal))
        (current-total-votes (get total-votes proposal))
    )

    ;; Validations
    (asserts! (<= current-block end-block) ERR_PROPOSAL_EXPIRED)
    (asserts! (is-eq (get status proposal) STATUS_ACTIVE) ERR_PROPOSAL_NOT_ACTIVE)
    (asserts! (not (has-voted proposal-id tx-sender)) ERR_ALREADY_VOTED)
    (asserts! (> voter-balance u0) ERR_INSUFFICIENT_TOKENS)

    ;; Record the vote
    (map-set votes {proposal-id: proposal-id, voter: tx-sender} {
        vote: vote,
        weight: voter-balance,
        block-height: current-block
    })

    ;; Update proposal vote counts
    (map-set proposals proposal-id (merge proposal {
        yes-votes: (if vote (+ current-yes-votes voter-balance) current-yes-votes),
        no-votes: (if vote current-no-votes (+ current-no-votes voter-balance)),
        total-votes: (+ current-total-votes voter-balance)
    }))

    ;; Update voter participation
    (map-set voter-participation tx-sender
        (+ (default-to u0 (map-get? voter-participation tx-sender)) u1))

    (log-vote-cast proposal-id tx-sender vote voter-balance)
    (ok true)
    )
)

;; Finalize proposal (can be called by anyone after voting period ends)
(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (current-block stacks-block-height)
        (end-block (get end-block proposal))
        (yes-votes (get yes-votes proposal))
        (no-votes (get no-votes proposal))
        (final-status (if (> yes-votes no-votes) STATUS_PASSED STATUS_REJECTED))
    )

    (asserts! (> current-block end-block) ERR_PROPOSAL_NOT_ENDED)
    (asserts! (is-eq (get status proposal) STATUS_ACTIVE) ERR_PROPOSAL_NOT_ACTIVE)

    (map-set proposals proposal-id (merge proposal {
        status: final-status
    }))

    (print {
        event: "proposal-finalized",
        proposal-id: proposal-id,
        status: final-status,
        yes-votes: yes-votes,
        no-votes: no-votes,
        block-height: current-block
    })

    (ok final-status)
    )
)

;; Administrative functions
(define-public (set-min-proposal-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (var-set min-proposal-threshold new-threshold)
        (ok true)
    )
)

(define-public (set-voting-duration (new-duration uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (asserts! (and (> new-duration u0) (<= new-duration u10080)) ERR_INVALID_DURATION)
        (var-set voting-duration new-duration)
        (ok true)
    )
)

;; Batch query functions for frontend
(define-read-only (get-proposals-by-status (status uint) (limit uint))
    (let (
        (counter (var-get proposal-counter))
    )
    ;; This is a simplified version - in production, you'd want more sophisticated querying
    (map get-proposal (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))
    )
)

(define-read-only (get-user-voting-history (user principal) (limit uint))
    ;; Returns voting participation count for now
    ;; In production, you'd implement more detailed history tracking
    (default-to u0 (map-get? voter-participation user))
)

;; Emergency functions
(define-public (emergency-pause-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
    (map-set proposals proposal-id (merge proposal {
        status: STATUS_EXPIRED
    }))
    (ok true)
    )
)

;; Initialize governance parameters
(map-set governance-params "quorum-threshold" u500000) ;; 50% of total supply needed for quorum
(map-set governance-params "execution-delay" u144) ;; 1 day delay before execution
