;; Community-Owned Internet - Network Governance Contract
;; Enables democratic decision-making about network policies, content filtering, and infrastructure investments
;; Manages voting on network upgrades, dispute resolution, and transparent financial management

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_PROPOSAL (err u402))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u403))
(define-constant ERR_ALREADY_VOTED (err u404))
(define-constant ERR_VOTING_CLOSED (err u405))
(define-constant ERR_INSUFFICIENT_STAKE (err u406))
(define-constant ERR_DISPUTE_NOT_FOUND (err u407))
(define-constant ERR_INVALID_AMOUNT (err u408))
(define-constant ERR_MEMBER_NOT_FOUND (err u409))

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var total-community-members uint u0)
(define-data-var governance-token-supply uint u1000000)
(define-data-var minimum-proposal-stake uint u1000)
(define-data-var voting-period uint u1008) ;; ~7 days in blocks
(define-data-var quorum-threshold uint u51) ;; 51% participation required
(define-data-var treasury-balance uint u0)

;; Data Maps
(define-map community-members principal {
    governance-tokens: uint,
    voting-power: uint,
    reputation-score: uint,
    join-date: uint,
    is-active: bool,
    proposals-created: uint,
    votes-cast: uint
})

(define-map proposals uint {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 30),
    voting-start: uint,
    voting-end: uint,
    yes-votes: uint,
    no-votes: uint,
    total-votes: uint,
    status: (string-ascii 20),
    execution-block: uint,
    required-funds: uint
})

(define-map proposal-votes {
    proposal-id: uint,
    voter: principal
} {
    vote: bool,
    voting-power: uint,
    timestamp: uint
})

(define-map network-policies (string-ascii 50) {
    policy-value: (string-ascii 200),
    last-updated: uint,
    updated-by: principal,
    approval-votes: uint
})

(define-map disputes uint {
    reporter: principal,
    accused: principal,
    dispute-type: (string-ascii 50),
    description: (string-ascii 300),
    evidence: (string-ascii 200),
    status: (string-ascii 20),
    resolution: (string-ascii 300),
    resolution-votes: uint,
    created-at: uint,
    resolved-at: uint
})

(define-map financial-records uint {
    transaction-type: (string-ascii 30),
    amount: uint,
    description: (string-ascii 200),
    timestamp: uint,
    approved-by: principal,
    proposal-id: uint
})

(define-data-var next-financial-record-id uint u1)

;; Member Management Functions
(define-public (join-community (initial-stake uint))
    (begin
        (asserts! (is-none (map-get? community-members tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (>= initial-stake (var-get minimum-proposal-stake)) ERR_INSUFFICIENT_STAKE)
        (map-set community-members tx-sender {
            governance-tokens: initial-stake,
            voting-power: initial-stake,
            reputation-score: u100,
            join-date: stacks-block-height,
            is-active: true,
            proposals-created: u0,
            votes-cast: u0
        })
        (var-set total-community-members (+ (var-get total-community-members) u1))
        (ok true)
    )
)

(define-public (update-member-reputation (member principal) (new-score uint))
    (let ((member-data (unwrap! (map-get? community-members member) ERR_MEMBER_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-score u200) ERR_INVALID_AMOUNT)
        (map-set community-members member 
            (merge member-data { 
                reputation-score: new-score,
                voting-power: (* (get governance-tokens member-data) (/ new-score u100))
            }))
        (ok true)
    )
)

;; Proposal Management Functions
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (proposal-type (string-ascii 30)) (required-funds uint))
    (let (
        (member-data (unwrap! (map-get? community-members tx-sender) ERR_MEMBER_NOT_FOUND))
        (proposal-id (var-get next-proposal-id))
    )
        (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
        (asserts! (>= (get governance-tokens member-data) (var-get minimum-proposal-stake)) ERR_INSUFFICIENT_STAKE)
        (map-set proposals proposal-id {
            creator: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            voting-start: stacks-block-height,
            voting-end: (+ stacks-block-height (var-get voting-period)),
            yes-votes: u0,
            no-votes: u0,
            total-votes: u0,
            status: "active",
            execution-block: u0,
            required-funds: required-funds
        })
        (map-set community-members tx-sender 
            (merge member-data { proposals-created: (+ (get proposals-created member-data) u1) }))
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let (
        (proposal-data (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (member-data (unwrap! (map-get? community-members tx-sender) ERR_MEMBER_NOT_FOUND))
    )
        (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
        (asserts! (<= stacks-block-height (get voting-end proposal-data)) ERR_VOTING_CLOSED)
        (asserts! (is-eq (get status proposal-data) "active") ERR_VOTING_CLOSED)
        (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender })) ERR_ALREADY_VOTED)
        
        (let (
            (voting-power (get voting-power member-data))
            (new-yes-votes (if vote (+ (get yes-votes proposal-data) voting-power) (get yes-votes proposal-data)))
            (new-no-votes (if vote (get no-votes proposal-data) (+ (get no-votes proposal-data) voting-power)))
            (new-total-votes (+ (get total-votes proposal-data) voting-power))
        )
            (map-set proposal-votes { proposal-id: proposal-id, voter: tx-sender } {
                vote: vote,
                voting-power: voting-power,
                timestamp: stacks-block-height
            })
            (map-set proposals proposal-id 
                (merge proposal-data {
                    yes-votes: new-yes-votes,
                    no-votes: new-no-votes,
                    total-votes: new-total-votes
                }))
            (map-set community-members tx-sender 
                (merge member-data { votes-cast: (+ (get votes-cast member-data) u1) }))
            (ok true)
        )
    )
)

(define-public (execute-proposal (proposal-id uint))
    (let ((proposal-data (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND)))
        (asserts! (> stacks-block-height (get voting-end proposal-data)) ERR_VOTING_CLOSED)
        (asserts! (is-eq (get status proposal-data) "active") ERR_INVALID_PROPOSAL)
        (let (
            (total-voting-power (* (var-get total-community-members) u100)) ;; Simplified calculation
            (participation-rate (/ (* (get total-votes proposal-data) u100) total-voting-power))
            (approval-rate (if (> (get total-votes proposal-data) u0)
                (/ (* (get yes-votes proposal-data) u100) (get total-votes proposal-data))
                u0))
        )
            (if (and 
                    (>= participation-rate (var-get quorum-threshold))
                    (> (get yes-votes proposal-data) (get no-votes proposal-data))
                )
                (begin
                    (map-set proposals proposal-id 
                        (merge proposal-data { 
                            status: "executed",
                            execution-block: stacks-block-height
                        }))
                    (if (> (get required-funds proposal-data) u0)
                        (var-set treasury-balance (- (var-get treasury-balance) (get required-funds proposal-data)))
                        true)
                    (ok "executed")
                )
                (begin
                    (map-set proposals proposal-id 
                        (merge proposal-data { status: "rejected" }))
                    (ok "rejected")
                )
            )
        )
    )
)

;; Policy Management Functions
(define-public (update-network-policy (policy-key (string-ascii 50)) (policy-value (string-ascii 200)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set network-policies policy-key {
            policy-value: policy-value,
            last-updated: stacks-block-height,
            updated-by: tx-sender,
            approval-votes: u0
        })
        (ok true)
    )
)

;; Dispute Resolution Functions
(define-public (create-dispute (accused principal) (dispute-type (string-ascii 50)) (description (string-ascii 300)) (evidence (string-ascii 200)))
    (let (
        (member-data (unwrap! (map-get? community-members tx-sender) ERR_MEMBER_NOT_FOUND))
        (dispute-id (var-get next-dispute-id))
    )
        (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
        (asserts! (>= (get reputation-score member-data) u50) ERR_UNAUTHORIZED)
        (map-set disputes dispute-id {
            reporter: tx-sender,
            accused: accused,
            dispute-type: dispute-type,
            description: description,
            evidence: evidence,
            status: "open",
            resolution: "",
            resolution-votes: u0,
            created-at: stacks-block-height,
            resolved-at: u0
        })
        (var-set next-dispute-id (+ dispute-id u1))
        (ok dispute-id)
    )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-ascii 300)))
    (let ((dispute-data (unwrap! (map-get? disputes dispute-id) ERR_DISPUTE_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status dispute-data) "open") ERR_INVALID_PROPOSAL)
        (map-set disputes dispute-id 
            (merge dispute-data {
                status: "resolved",
                resolution: resolution,
                resolved-at: stacks-block-height
            }))
        (ok true)
    )
)

;; Financial Management Functions
(define-public (add-treasury-funds (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (var-set treasury-balance (+ (var-get treasury-balance) amount))
        (unwrap-panic (record-financial-transaction "deposit" amount "Treasury funding" u0))
        (ok true)
    )
)

(define-public (record-financial-transaction (tx-type (string-ascii 30)) (amount uint) (description (string-ascii 200)) (proposal-id uint))
    (let ((record-id (var-get next-financial-record-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set financial-records record-id {
            transaction-type: tx-type,
            amount: amount,
            description: description,
            timestamp: stacks-block-height,
            approved-by: tx-sender,
            proposal-id: proposal-id
        })
        (var-set next-financial-record-id (+ record-id u1))
        (ok record-id)
    )
)

;; Administrative Functions
(define-public (update-governance-parameters (new-stake uint) (new-period uint) (new-quorum uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> new-stake u0) (> new-period u0) (<= new-quorum u100)) ERR_INVALID_AMOUNT)
        (var-set minimum-proposal-stake new-stake)
        (var-set voting-period new-period)
        (var-set quorum-threshold new-quorum)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-member-info (member principal))
    (map-get? community-members member)
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-network-policy (policy-key (string-ascii 50)))
    (map-get? network-policies policy-key)
)

(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes dispute-id)
)

(define-read-only (get-financial-record (record-id uint))
    (map-get? financial-records record-id)
)

(define-read-only (get-governance-stats)
    {
        total-members: (var-get total-community-members),
        token-supply: (var-get governance-token-supply),
        min-stake: (var-get minimum-proposal-stake),
        voting-period: (var-get voting-period),
        quorum-threshold: (var-get quorum-threshold),
        treasury-balance: (var-get treasury-balance),
        next-proposal-id: (var-get next-proposal-id),
        next-dispute-id: (var-get next-dispute-id)
    }
)

(define-read-only (calculate-voting-power (member principal))
    (let ((member-data (map-get? community-members member)))
        (match member-data
            data (get voting-power data)
            u0
        )
    )
)


