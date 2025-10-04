;; Union Summit Parliament - DAO Governance Platform
;; A three-tier democratic governance system with progressive stake democracy

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-tier (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-stake (err u105))
(define-constant err-proposal-not-active (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-proposal-expired (err u108))

;; Governance Tiers
(define-constant tier-contributor u1)
(define-constant tier-specialist u2)
(define-constant tier-executive u3)

;; Minimum stakes for each tier
(define-constant min-stake-contributor u1000)
(define-constant min-stake-specialist u5000)
(define-constant min-stake-executive u10000)

;; Data Variables
(define-data-var proposal-nonce uint u0)
(define-data-var voting-period uint u1440) ;; blocks (~10 days)

;; Data Maps

;; Member management
(define-map members 
    principal 
    {
        stake: uint,
        tier: uint,
        contribution-score: uint,
        trust-score: uint,
        join-height: uint,
        active: bool
    }
)

;; Proposals
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        description: (string-utf8 1024),
        tier-required: uint,
        votes-for: uint,
        votes-against: uint,
        start-height: uint,
        end-height: uint,
        executed: bool,
        passed: bool
    }
)

;; Voting records
(define-map votes
    {proposal-id: uint, voter: principal}
    {vote: bool, weight: uint, voted-at: uint}
)

;; Tier permissions
(define-map tier-permissions
    uint
    {
        can-propose: bool,
        can-vote: bool,
        can-execute: bool,
        vote-weight-multiplier: uint
    }
)

;; Initialize tier permissions
(map-set tier-permissions tier-contributor {
    can-propose: true,
    can-vote: true,
    can-execute: false,
    vote-weight-multiplier: u1
})

(map-set tier-permissions tier-specialist {
    can-propose: true,
    can-vote: true,
    can-execute: true,
    vote-weight-multiplier: u2
})

(map-set tier-permissions tier-executive {
    can-propose: true,
    can-vote: true,
    can-execute: true,
    vote-weight-multiplier: u3
})

;; Read-only functions

(define-read-only (get-member (member principal))
    (map-get? members member)
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-tier-permissions (tier uint))
    (map-get? tier-permissions tier)
)

(define-read-only (get-voting-period)
    (ok (var-get voting-period))
)

(define-read-only (calculate-voting-weight (member principal))
    (let
        (
            (member-data (unwrap! (map-get? members member) (err u0)))
            (tier (get tier member-data))
            (tier-perms (unwrap! (map-get? tier-permissions tier) (err u0)))
            (base-weight (get stake member-data))
            (multiplier (get vote-weight-multiplier tier-perms))
        )
        (ok (* base-weight multiplier))
    )
)

(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
            (let
                (
                    (current-height block-height)
                    (end-height (get end-height proposal-data))
                    (executed (get executed proposal-data))
                )
                (ok (and 
                    (<= current-height end-height)
                    (not executed)
                ))
            )
        (err err-not-found)
    )
)

;; Public functions

;; Member registration
(define-public (register-member (stake-amount uint))
    (let
        (
            (caller tx-sender)
            (existing-member (map-get? members caller))
        )
        (asserts! (is-none existing-member) err-already-exists)
        (asserts! (>= stake-amount min-stake-contributor) err-insufficient-stake)
        
        (map-set members caller {
            stake: stake-amount,
            tier: tier-contributor,
            contribution-score: u0,
            trust-score: u50,
            join-height: block-height,
            active: true
        })
        (ok true)
    )
)

;; Update member tier
(define-public (update-member-tier (member principal) (new-tier uint))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-found))
            (current-stake (get stake member-data))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (or 
            (is-eq new-tier tier-contributor)
            (is-eq new-tier tier-specialist)
            (is-eq new-tier tier-executive)
        ) err-invalid-tier)
        
        ;; Check minimum stake requirements
        (asserts! (if (is-eq new-tier tier-specialist)
            (>= current-stake min-stake-specialist)
            (if (is-eq new-tier tier-executive)
                (>= current-stake min-stake-executive)
                true
            )
        ) err-insufficient-stake)
        
        (map-set members member 
            (merge member-data {tier: new-tier})
        )
        (ok true)
    )
)

;; Increase stake
(define-public (increase-stake (amount uint))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (current-stake (get stake member-data))
            (new-stake (+ current-stake amount))
        )
        (map-set members caller
            (merge member-data {stake: new-stake})
        )
        (ok new-stake)
    )
)

;; Update contribution score
(define-public (update-contribution-score (member principal) (score-increase uint))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-found))
            (current-score (get contribution-score member-data))
            (new-score (+ current-score score-increase))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set members member
            (merge member-data {contribution-score: new-score})
        )
        (ok new-score)
    )
)

;; Create proposal
(define-public (create-proposal 
    (title (string-ascii 256))
    (description (string-utf8 1024))
    (tier-required uint))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (member-tier (get tier member-data))
            (tier-perms (unwrap! (map-get? tier-permissions member-tier) err-invalid-tier))
            (proposal-id (+ (var-get proposal-nonce) u1))
            (end-height (+ block-height (var-get voting-period)))
        )
        (asserts! (get active member-data) err-unauthorized)
        (asserts! (get can-propose tier-perms) err-unauthorized)
        
        (map-set proposals proposal-id {
            proposer: caller,
            title: title,
            description: description,
            tier-required: tier-required,
            votes-for: u0,
            votes-against: u0,
            start-height: block-height,
            end-height: end-height,
            executed: false,
            passed: false
        })
        
        (var-set proposal-nonce proposal-id)
        (ok proposal-id)
    )
)

;; Cast vote
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (proposal-data (unwrap! (map-get? proposals proposal-id) err-not-found))
            (member-tier (get tier member-data))
            (tier-perms (unwrap! (map-get? tier-permissions member-tier) err-invalid-tier))
            (vote-weight (unwrap! (calculate-voting-weight caller) err-unauthorized))
            (existing-vote (map-get? votes {proposal-id: proposal-id, voter: caller}))
        )
        (asserts! (get active member-data) err-unauthorized)
        (asserts! (get can-vote tier-perms) err-unauthorized)
        (asserts! (>= member-tier (get tier-required proposal-data)) err-unauthorized)
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (unwrap! (is-proposal-active proposal-id) err-proposal-not-active) err-proposal-expired)
        
        ;; Record vote
        (map-set votes 
            {proposal-id: proposal-id, voter: caller}
            {vote: vote-for, weight: vote-weight, voted-at: block-height}
        )
        
        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal-data {
                votes-for: (if vote-for 
                    (+ (get votes-for proposal-data) vote-weight)
                    (get votes-for proposal-data)
                ),
                votes-against: (if vote-for
                    (get votes-against proposal-data)
                    (+ (get votes-against proposal-data) vote-weight)
                )
            })
        )
        
        (ok true)
    )
)

;; Execute proposal
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (proposal-data (unwrap! (map-get? proposals proposal-id) err-not-found))
            (member-tier (get tier member-data))
            (tier-perms (unwrap! (map-get? tier-permissions member-tier) err-invalid-tier))
            (votes-for (get votes-for proposal-data))
            (votes-against (get votes-against proposal-data))
            (total-votes (+ votes-for votes-against))
            (passed (and (> total-votes u0) (> votes-for votes-against)))
        )
        (asserts! (get can-execute tier-perms) err-unauthorized)
        (asserts! (not (get executed proposal-data)) err-unauthorized)
        (asserts! (> block-height (get end-height proposal-data)) err-proposal-not-active)
        
        (map-set proposals proposal-id
            (merge proposal-data {
                executed: true,
                passed: passed
            })
        )
        
        (ok passed)
    )
)

;; Admin functions

(define-public (set-voting-period (new-period uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set voting-period new-period)
        (ok true)
    )
)

(define-public (deactivate-member (member principal))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set members member
            (merge member-data {active: false})
        )
        (ok true)
    )
)
