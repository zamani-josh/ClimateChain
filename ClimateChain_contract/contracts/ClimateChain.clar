;; title: ClimateChain
;; version: 1.0.0
;; summary: Climate initiative prioritization via community consensus
;; description: This contract allows community members to propose climate initiatives,
;;              vote on them, and reach consensus on which initiatives to prioritize.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-initiative-closed (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-input (err u105))

;; data vars
;;
(define-data-var initiative-nonce uint u0)

;; data maps
;;
;; Store initiative details
(define-map initiatives
    uint
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        proposer: principal,
        votes-for: uint,
        votes-against: uint,
        total-votes: uint,
        is-active: bool,
        created-at: uint
    }
)

;; Track individual votes to prevent double voting
(define-map votes
    {initiative-id: uint, voter: principal}
    {vote: bool, voted-at: uint}
)

;; Track user reputation based on participation
(define-map user-reputation
    principal
    {
        initiatives-proposed: uint,
        votes-cast: uint,
        reputation-score: uint
    }
)

;; public functions
;;

;; Propose a new climate initiative
(define-public (propose-initiative (title (string-ascii 100)) (description (string-ascii 500)))
    (let
        (
            (initiative-id (var-get initiative-nonce))
        )
        ;; Validate input
        (asserts! (> (len title) u0) err-invalid-input)
        (asserts! (> (len description) u0) err-invalid-input)

        ;; Create the initiative
        (map-set initiatives
            initiative-id
            {
                title: title,
                description: description,
                proposer: tx-sender,
                votes-for: u0,
                votes-against: u0,
                total-votes: u0,
                is-active: true,
                created-at: burn-block-height
            }
        )

        ;; Update proposer's reputation
        (update-user-reputation tx-sender u1 u0)

        ;; Increment initiative counter
        (var-set initiative-nonce (+ initiative-id u1))

        (ok initiative-id)
    )
)

;; Vote on an initiative
(define-public (vote-on-initiative (initiative-id uint) (vote-for bool))
    (let
        (
            (initiative (unwrap! (map-get? initiatives initiative-id) err-not-found))
            (existing-vote (map-get? votes {initiative-id: initiative-id, voter: tx-sender}))
        )
        ;; Check if initiative is active
        (asserts! (get is-active initiative) err-initiative-closed)

        ;; Check if user hasn't voted already
        (asserts! (is-none existing-vote) err-already-voted)

        ;; Record the vote
        (map-set votes
            {initiative-id: initiative-id, voter: tx-sender}
            {vote: vote-for, voted-at: burn-block-height}
        )

        ;; Update initiative vote counts
        (map-set initiatives
            initiative-id
            (merge initiative {
                votes-for: (if vote-for (+ (get votes-for initiative) u1) (get votes-for initiative)),
                votes-against: (if vote-for (get votes-against initiative) (+ (get votes-against initiative) u1)),
                total-votes: (+ (get total-votes initiative) u1)
            })
        )

        ;; Update voter's reputation
        (update-user-reputation tx-sender u0 u1)

        (ok true)
    )
)

;; Close an initiative (only the proposer or contract owner can do this)
(define-public (close-initiative (initiative-id uint))
    (let
        (
            (initiative (unwrap! (map-get? initiatives initiative-id) err-not-found))
        )
        ;; Check authorization
        (asserts! (or
            (is-eq tx-sender (get proposer initiative))
            (is-eq tx-sender contract-owner)
        ) err-unauthorized)

        ;; Mark initiative as inactive
        (map-set initiatives
            initiative-id
            (merge initiative {is-active: false})
        )

        (ok true)
    )
)

;; read only functions
;;

;; Get initiative details
(define-read-only (get-initiative (initiative-id uint))
    (ok (map-get? initiatives initiative-id))
)

;; Get user's vote on a specific initiative
(define-read-only (get-user-vote (initiative-id uint) (user principal))
    (ok (map-get? votes {initiative-id: initiative-id, voter: user}))
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
    (ok (map-get? user-reputation user))
)

;; Get total number of initiatives
(define-read-only (get-initiative-count)
    (ok (var-get initiative-nonce))
)

;; Calculate consensus percentage for an initiative
(define-read-only (get-consensus-percentage (initiative-id uint))
    (let
        (
            (initiative (unwrap! (map-get? initiatives initiative-id) err-not-found))
            (total (get total-votes initiative))
            (votes-for (get votes-for initiative))
        )
        (if (is-eq total u0)
            (ok u0)
            (ok (/ (* votes-for u100) total))
        )
    )
)

;; Check if an initiative has reached consensus (>66% approval)
(define-read-only (has-consensus (initiative-id uint))
    (let
        (
            (percentage (unwrap! (get-consensus-percentage initiative-id) err-not-found))
        )
        (ok (>= percentage u66))
    )
)

;; Get initiative ranking by approval percentage
(define-read-only (get-initiative-status (initiative-id uint))
    (let
        (
            (initiative (unwrap! (map-get? initiatives initiative-id) err-not-found))
            (consensus-pct (unwrap! (get-consensus-percentage initiative-id) err-not-found))
        )
        (ok {
            initiative-id: initiative-id,
            title: (get title initiative),
            is-active: (get is-active initiative),
            votes-for: (get votes-for initiative),
            votes-against: (get votes-against initiative),
            total-votes: (get total-votes initiative),
            consensus-percentage: consensus-pct,
            has-consensus: (>= consensus-pct u66)
        })
    )
)

;; private functions
;;

;; Update user reputation
(define-private (update-user-reputation (user principal) (proposals-delta uint) (votes-delta uint))
    (let
        (
            (current-rep (default-to
                {initiatives-proposed: u0, votes-cast: u0, reputation-score: u0}
                (map-get? user-reputation user)
            ))
        )
        (map-set user-reputation
            user
            {
                initiatives-proposed: (+ (get initiatives-proposed current-rep) proposals-delta),
                votes-cast: (+ (get votes-cast current-rep) votes-delta),
                reputation-score: (+ (get reputation-score current-rep) (+ (* proposals-delta u10) (* votes-delta u1)))
            }
        )
        true
    )
)
