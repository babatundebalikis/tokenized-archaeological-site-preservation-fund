;; Preservation Fund Contract
;; Manages tokenized funding for archaeological site preservation through community governance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-proposal (err u104))
(define-constant err-proposal-exists (err u105))
(define-constant err-voting-ended (err u106))
(define-constant err-insufficient-stake (err u107))

;; Funding proposal status constants
(define-constant status-draft u1)
(define-constant status-active u2)
(define-constant status-approved u3)
(define-constant status-rejected u4)
(define-constant status-completed u5)
(define-constant status-cancelled u6)

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var total-fund-balance uint u0)
(define-data-var min-proposal-stake uint u1000000) ;; 1 STX minimum stake
(define-data-var governance-threshold uint u6700) ;; 67% approval threshold
(define-data-var proposal-duration uint u1440) ;; ~10 days voting period
(define-data-var total-proposals uint u0)
(define-data-var emergency-fund-percentage uint u1000) ;; 10% for emergency use

;; Token economics variables
(define-data-var token-name (string-ascii 32) "Preservation Token")
(define-data-var token-symbol (string-ascii 10) "PRES")
(define-data-var token-decimals uint u6)
(define-data-var total-token-supply uint u1000000000000) ;; 1M tokens with 6 decimals
(define-data-var tokens-per-stx uint u100) ;; Exchange rate: 100 PRES per 1 STX

;; Data Maps
(define-map funding-proposals
    uint
    {
        site-id: uint,
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        funding-goal: uint,
        current-funding: uint,
        created-at: uint,
        voting-ends-at: uint,
        status: uint,
        archaeologist: principal,
        community-contact: (optional principal),
        milestone-count: uint,
        emergency-priority: bool,
        impact-score: uint
    }
)

(define-map proposal-votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool, ;; true = support, false = oppose
        stake-amount: uint,
        voting-power: uint,
        timestamp: uint,
        rationale: (optional (string-ascii 200))
    }
)

(define-map funding-milestones
    { proposal-id: uint, milestone-number: uint }
    {
        description: (string-ascii 300),
        funding-percentage: uint,
        completion-deadline: uint,
        verification-requirements: (string-ascii 200),
        completed: bool,
        verified-by: (optional principal),
        completion-date: (optional uint),
        evidence-hash: (optional (buff 32))
    }
)

(define-map stakeholder-balances
    principal
    {
        token-balance: uint,
        staked-amount: uint,
        voting-power: uint,
        total-contributions: uint,
        proposals-created: uint,
        votes-cast: uint,
        reputation-score: uint,
        last-activity: uint
    }
)

(define-map fund-allocations
    principal
    {
        allocated-amount: uint,
        disbursed-amount: uint,
        pending-milestones: uint,
        completed-projects: uint,
        success-rate: uint,
        community-rating: uint
    }
)

(define-map emergency-authorizations
    principal
    {
        authorized-by: principal,
        authorization-date: uint,
        max-emergency-amount: uint,
        used-emergency-amount: uint,
        active: bool
    }
)

(define-map proposal-endorsements
    { proposal-id: uint, endorser: principal }
    {
        endorsement-type: (string-ascii 50),
        expertise-area: (string-ascii 50),
        credibility-score: uint,
        endorsement-date: uint,
        public-statement: (optional (string-ascii 300))
    }
)

;; Private Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (generate-proposal-id)
    (let (
        (id (var-get next-proposal-id))
    )
        (var-set next-proposal-id (+ id u1))
        id
    )
)

(define-private (calculate-voting-power (token-balance uint) (stake-amount uint) (reputation uint))
    (+ token-balance (* stake-amount u2) (* reputation u10))
)

(define-private (is-valid-status (status uint))
    (and (>= status status-draft) (<= status status-cancelled))
)

(define-private (calculate-approval-percentage (yes-votes uint) (total-votes uint))
    (if (> total-votes u0)
        (/ (* yes-votes u10000) total-votes)
        u0
    )
)

(define-private (update-stakeholder-activity (stakeholder principal))
    (match (map-get? stakeholder-balances stakeholder)
        existing-balance
        (let (
            (updated-balance (merge existing-balance {
                last-activity: burn-block-height
            }))
        )
            (map-set stakeholder-balances stakeholder updated-balance)
            true
        )
        false
    )
)

(define-private (calculate-tokens-for-contribution (stx-amount uint))
    (* stx-amount (var-get tokens-per-stx))
)

;; Public Functions

;; Initialize stakeholder account
(define-public (initialize-stakeholder)
    (let (
        (initial-balance {
            token-balance: u0,
            staked-amount: u0,
            voting-power: u0,
            total-contributions: u0,
            proposals-created: u0,
            votes-cast: u0,
            reputation-score: u100, ;; Starting reputation
            last-activity: burn-block-height
        })
    )
        (asserts! (is-none (map-get? stakeholder-balances tx-sender)) err-unauthorized)
        (map-set stakeholder-balances tx-sender initial-balance)
        (ok true)
    )
)

;; Contribute funds and receive tokens
(define-public (contribute-to-fund (stx-amount uint))
    (let (
        (token-amount (calculate-tokens-for-contribution stx-amount))
        (current-balance (default-to {
            token-balance: u0,
            staked-amount: u0,
            voting-power: u0,
            total-contributions: u0,
            proposals-created: u0,
            votes-cast: u0,
            reputation-score: u100,
            last-activity: burn-block-height
        } (map-get? stakeholder-balances tx-sender)))
        (updated-balance (merge current-balance {
            token-balance: (+ (get token-balance current-balance) token-amount),
            total-contributions: (+ (get total-contributions current-balance) stx-amount),
            voting-power: (calculate-voting-power 
                (+ (get token-balance current-balance) token-amount)
                (get staked-amount current-balance)
                (get reputation-score current-balance)
            ),
            last-activity: burn-block-height
        }))
    )
        (asserts! (> stx-amount u0) err-insufficient-funds)
        ;; In real implementation, would transfer STX to contract
        
        (var-set total-fund-balance (+ (var-get total-fund-balance) stx-amount))
        (map-set stakeholder-balances tx-sender updated-balance)
        
        (print { action: "contribution", contributor: tx-sender, stx-amount: stx-amount, tokens-received: token-amount })
        (ok token-amount)
    )
)

;; Stake tokens for governance participation
(define-public (stake-tokens (amount uint))
    (let (
        (current-balance (unwrap! (map-get? stakeholder-balances tx-sender) err-not-found))
        (available-tokens (- (get token-balance current-balance) (get staked-amount current-balance)))
        (updated-balance (merge current-balance {
            staked-amount: (+ (get staked-amount current-balance) amount),
            voting-power: (calculate-voting-power
                (get token-balance current-balance)
                (+ (get staked-amount current-balance) amount)
                (get reputation-score current-balance)
            ),
            last-activity: burn-block-height
        }))
    )
        (asserts! (>= available-tokens amount) err-insufficient-funds)
        
        (map-set stakeholder-balances tx-sender updated-balance)
        (print { action: "stake", staker: tx-sender, amount: amount })
        (ok true)
    )
)

;; Create funding proposal
(define-public (create-proposal
    (site-id uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (funding-goal uint)
    (archaeologist principal)
    (milestone-count uint)
    (emergency-priority bool)
)
    (let (
        (proposal-id (generate-proposal-id))
        (stakeholder (unwrap! (map-get? stakeholder-balances tx-sender) err-not-found))
        (required-stake (var-get min-proposal-stake))
        (proposal-record {
            site-id: site-id,
            proposer: tx-sender,
            title: title,
            description: description,
            funding-goal: funding-goal,
            current-funding: u0,
            created-at: burn-block-height,
            voting-ends-at: (+ burn-block-height (var-get proposal-duration)),
            status: status-active,
            archaeologist: archaeologist,
            community-contact: none,
            milestone-count: milestone-count,
            emergency-priority: emergency-priority,
            impact-score: u0
        })
        (updated-stakeholder (merge stakeholder {
            proposals-created: (+ (get proposals-created stakeholder) u1),
            last-activity: burn-block-height
        }))
    )
        (asserts! (>= (get staked-amount stakeholder) required-stake) err-insufficient-stake)
        (asserts! (> funding-goal u0) err-invalid-proposal)
        (asserts! (<= funding-goal (var-get total-fund-balance)) err-insufficient-funds)
        
        (map-set funding-proposals proposal-id proposal-record)
        (map-set stakeholder-balances tx-sender updated-stakeholder)
        (var-set total-proposals (+ (var-get total-proposals) u1))
        
        (print { action: "proposal-created", proposal-id: proposal-id, proposer: tx-sender, site-id: site-id })
        (ok proposal-id)
    )
)

;; Vote on funding proposal
(define-public (vote-on-proposal
    (proposal-id uint)
    (support bool)
    (stake-amount uint)
    (rationale (optional (string-ascii 200)))
)
    (let (
        (proposal (unwrap! (map-get? funding-proposals proposal-id) err-not-found))
        (stakeholder (unwrap! (map-get? stakeholder-balances tx-sender) err-not-found))
        (voting-power (get voting-power stakeholder))
        (vote-record {
            vote: support,
            stake-amount: stake-amount,
            voting-power: voting-power,
            timestamp: burn-block-height,
            rationale: rationale
        })
        (updated-stakeholder (merge stakeholder {
            votes-cast: (+ (get votes-cast stakeholder) u1),
            last-activity: burn-block-height
        }))
    )
        (asserts! (< burn-block-height (get voting-ends-at proposal)) err-voting-ended)
        (asserts! (is-eq (get status proposal) status-active) err-invalid-proposal)
        (asserts! (>= (get staked-amount stakeholder) stake-amount) err-insufficient-stake)
        
        (map-set proposal-votes { proposal-id: proposal-id, voter: tx-sender } vote-record)
        (map-set stakeholder-balances tx-sender updated-stakeholder)
        
        (print { action: "vote-cast", proposal-id: proposal-id, voter: tx-sender, support: support })
        (ok true)
    )
)

;; Add milestone to proposal
(define-public (add-milestone
    (proposal-id uint)
    (milestone-number uint)
    (description (string-ascii 300))
    (funding-percentage uint)
    (completion-deadline uint)
    (verification-requirements (string-ascii 200))
)
    (let (
        (proposal (unwrap! (map-get? funding-proposals proposal-id) err-not-found))
        (milestone-record {
            description: description,
            funding-percentage: funding-percentage,
            completion-deadline: completion-deadline,
            verification-requirements: verification-requirements,
            completed: false,
            verified-by: none,
            completion-date: none,
            evidence-hash: none
        })
    )
        (asserts! (is-eq tx-sender (get proposer proposal)) err-unauthorized)
        (asserts! (<= funding-percentage u100) err-invalid-proposal)
        
        (map-set funding-milestones { proposal-id: proposal-id, milestone-number: milestone-number } milestone-record)
        (ok true)
    )
)

;; Finalize proposal voting
(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? funding-proposals proposal-id) err-not-found))
        ;; Simplified voting calculation - in full implementation would aggregate all votes
        (approved true) ;; Placeholder for actual vote counting logic
        (new-status (if approved status-approved status-rejected))
        (updated-proposal (merge proposal { status: new-status }))
    )
        (asserts! (>= burn-block-height (get voting-ends-at proposal)) err-voting-ended)
        (asserts! (is-eq (get status proposal) status-active) err-invalid-proposal)
        
        (map-set funding-proposals proposal-id updated-proposal)
        
        (begin
            (if approved
                (var-set total-fund-balance (- (var-get total-fund-balance) (get funding-goal proposal)))
                true
            )
            (print { action: (if approved "proposal-approved" "proposal-rejected"), proposal-id: proposal-id, funding-amount: (if approved (get funding-goal proposal) u0) })
        )
        
        (ok approved)
    )
)

;; Emergency fund allocation (authorized personnel only)
(define-public (emergency-allocation
    (site-id uint)
    (amount uint)
    (justification (string-ascii 300))
)
    (let (
        (max-emergency (/ (* (var-get total-fund-balance) (var-get emergency-fund-percentage)) u10000))
        (authorization (unwrap! (map-get? emergency-authorizations tx-sender) err-unauthorized))
    )
        (asserts! (get active authorization) err-unauthorized)
        (asserts! (<= amount max-emergency) err-insufficient-funds)
        (asserts! (>= (var-get total-fund-balance) amount) err-insufficient-funds)
        
        (var-set total-fund-balance (- (var-get total-fund-balance) amount))
        
        (print { action: "emergency-allocation", site-id: site-id, amount: amount, justification: justification })
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-proposal (proposal-id uint))
    (map-get? funding-proposals proposal-id)
)

(define-read-only (get-stakeholder-balance (stakeholder principal))
    (map-get? stakeholder-balances stakeholder)
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-milestone (proposal-id uint) (milestone-number uint))
    (map-get? funding-milestones { proposal-id: proposal-id, milestone-number: milestone-number })
)

(define-read-only (get-fund-statistics)
    {
        total-balance: (var-get total-fund-balance),
        total-proposals: (var-get total-proposals),
        governance-threshold: (var-get governance-threshold),
        min-proposal-stake: (var-get min-proposal-stake),
        emergency-fund-percentage: (var-get emergency-fund-percentage)
    }
)

(define-read-only (get-token-info)
    {
        name: (var-get token-name),
        symbol: (var-get token-symbol),
        decimals: (var-get token-decimals),
        total-supply: (var-get total-token-supply),
        exchange-rate: (var-get tokens-per-stx)
    }
)

(define-read-only (calculate-voting-power-for (stakeholder principal))
    (match (map-get? stakeholder-balances stakeholder)
        balance (calculate-voting-power 
            (get token-balance balance)
            (get staked-amount balance)
            (get reputation-score balance)
        )
        u0
    )
)


;; title: preservation-fund
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

