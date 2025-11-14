;; Community Telecom Infrastructure Fund
;; A decentralized system for residents to co-fund telecom infrastructure and share revenue

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-funds (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-project-not-found (err u103))
(define-constant err-project-already-exists (err u104))
(define-constant err-project-not-active (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-insufficient-shares (err u107))
(define-constant err-no-rewards-available (err u108))
(define-constant err-invalid-percentage (err u109))
(define-constant err-project-fully-funded (err u110))
(define-constant err-min-contribution-not-met (err u111))
(define-constant err-max-contribution-exceeded (err u112))
(define-constant err-withdrawal-locked (err u113))
(define-constant err-milestone-not-found (err u114))
(define-constant err-milestone-already-completed (err u115))

;; Minimum contribution: 100 STX
(define-constant min-contribution u100000000)
;; Maximum contribution per user: 10000 STX
(define-constant max-contribution-per-user u10000000000)
;; Withdrawal lock period: 144 blocks (~1 day)
(define-constant withdrawal-lock-period u144)

;; Data Variables
(define-data-var total-shares uint u0)
(define-data-var total-funds-raised uint u0)
(define-data-var total-revenue-collected uint u0)
(define-data-var total-revenue-distributed uint u0)
(define-data-var project-id-nonce uint u0)
(define-data-var milestone-id-nonce uint u0)
(define-data-var revenue-pool uint u0)

;; Data Maps
(define-map shareholders
  principal
  {
    shares: uint,
    total-contributed: uint,
    last-contribution-block: uint,
    rewards-claimed: uint,
    pending-rewards: uint
  }
)

(define-map infrastructure-projects
  uint
  {
    project-name: (string-ascii 100),
    funding-goal: uint,
    funds-raised: uint,
    is-active: bool,
    is-funded: bool,
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    creator: principal
  }
)

(define-map project-milestones
  uint
  {
    project-id: uint,
    milestone-name: (string-ascii 100),
    allocated-amount: uint,
    is-completed: bool,
    completed-at: uint
  }
)

(define-map project-votes
  { project-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

(define-map shareholder-contributions
  { shareholder: principal, project-id: uint }
  uint
)

;; Read-only functions
(define-read-only (get-shareholder-info (shareholder principal))
  (default-to
    { shares: u0, total-contributed: u0, last-contribution-block: u0, rewards-claimed: u0, pending-rewards: u0 }
    (map-get? shareholders shareholder)
  )
)

(define-read-only (get-project-info (project-id uint))
  (map-get? infrastructure-projects project-id)
)

(define-read-only (get-milestone-info (milestone-id uint))
  (map-get? project-milestones milestone-id)
)

(define-read-only (get-total-shares)
  (var-get total-shares)
)

(define-read-only (get-total-funds-raised)
  (var-get total-funds-raised)
)

(define-read-only (get-total-revenue-collected)
  (var-get total-revenue-collected)
)

(define-read-only (get-revenue-pool)
  (var-get revenue-pool)
)

(define-read-only (calculate-shareholder-percentage (shareholder principal))
  (let
    (
      (shareholder-data (get-shareholder-info shareholder))
      (shareholder-shares (get shares shareholder-data))
      (total (var-get total-shares))
    )
    (if (> total u0)
      (/ (* shareholder-shares u10000) total)
      u0
    )
  )
)

(define-read-only (calculate-pending-rewards (shareholder principal))
  (let
    (
      (shareholder-data (get-shareholder-info shareholder))
      (shareholder-shares (get shares shareholder-data))
      (total (var-get total-shares))
      (pool (var-get revenue-pool))
    )
    (if (and (> total u0) (> pool u0))
      (/ (* pool shareholder-shares) total)
      u0
    )
  )
)

(define-read-only (get-project-vote (project-id uint) (voter principal))
  (map-get? project-votes { project-id: project-id, voter: voter })
)

(define-read-only (get-contribution-to-project (shareholder principal) (project-id uint))
  (default-to u0 (map-get? shareholder-contributions { shareholder: shareholder, project-id: project-id }))
)

;; Public functions
(define-public (contribute-to-fund (amount uint))
  (let
    (
      (contributor tx-sender)
      (current-data (get-shareholder-info contributor))
      (current-shares (get shares current-data))
      (current-contributed (get total-contributed current-data))
      (new-total-contributed (+ current-contributed amount))
    )
    (asserts! (>= amount min-contribution) err-min-contribution-not-met)
    (asserts! (<= new-total-contributed max-contribution-per-user) err-max-contribution-exceeded)
    
    (try! (stx-transfer? amount contributor (as-contract tx-sender)))
    
    (map-set shareholders
      contributor
      {
        shares: (+ current-shares amount),
        total-contributed: new-total-contributed,
        last-contribution-block: burn-block-height,
        rewards-claimed: (get rewards-claimed current-data),
        pending-rewards: (get pending-rewards current-data)
      }
    )
    
    (var-set total-shares (+ (var-get total-shares) amount))
    (var-set total-funds-raised (+ (var-get total-funds-raised) amount))
    
    (ok amount)
  )
)

(define-public (create-infrastructure-project (project-name (string-ascii 100)) (funding-goal uint))
  (let
    (
      (new-project-id (+ (var-get project-id-nonce) u1))
      (creator tx-sender)
    )
    (asserts! (> funding-goal u0) err-invalid-amount)
    
    (map-set infrastructure-projects
      new-project-id
      {
        project-name: project-name,
        funding-goal: funding-goal,
        funds-raised: u0,
        is-active: true,
        is-funded: false,
        votes-for: u0,
        votes-against: u0,
        created-at: burn-block-height,
        creator: creator
      }
    )
    
    (var-set project-id-nonce new-project-id)
    (ok new-project-id)
  )
)

(define-public (vote-on-project (project-id uint) (vote-for bool))
  (let
    (
      (voter tx-sender)
      (voter-data (get-shareholder-info voter))
      (voter-shares (get shares voter-data))
      (project (unwrap! (get-project-info project-id) err-project-not-found))
      (existing-vote (get-project-vote project-id voter))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (> voter-shares u0) err-insufficient-shares)
    (asserts! (get is-active project) err-project-not-active)
    
    (map-set project-votes
      { project-id: project-id, voter: voter }
      { vote: vote-for, weight: voter-shares }
    )
    
    (map-set infrastructure-projects
      project-id
      (merge project
        {
          votes-for: (if vote-for (+ (get votes-for project) voter-shares) (get votes-for project)),
          votes-against: (if vote-for (get votes-against project) (+ (get votes-against project) voter-shares))
        }
      )
    )
    
    (ok true)
  )
)

(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (funder tx-sender)
      (funder-data (get-shareholder-info funder))
      (project (unwrap! (get-project-info project-id) err-project-not-found))
      (current-project-contribution (get-contribution-to-project funder project-id))
    )
    (asserts! (get is-active project) err-project-not-active)
    (asserts! (not (get is-funded project)) err-project-fully-funded)
    (asserts! (>= amount min-contribution) err-min-contribution-not-met)
    (asserts! (> (get shares funder-data) u0) err-insufficient-shares)
    
    (try! (stx-transfer? amount funder (as-contract tx-sender)))
    
    (let
      (
        (new-funds-raised (+ (get funds-raised project) amount))
        (is-now-funded (>= new-funds-raised (get funding-goal project)))
      )
      (map-set infrastructure-projects
        project-id
        (merge project
          {
            funds-raised: new-funds-raised,
            is-funded: is-now-funded
          }
        )
      )
      
      (map-set shareholder-contributions
        { shareholder: funder, project-id: project-id }
        (+ current-project-contribution amount)
      )
      
      (ok is-now-funded)
    )
  )
)

(define-public (create-project-milestone (project-id uint) (milestone-name (string-ascii 100)) (allocated-amount uint))
  (let
    (
      (new-milestone-id (+ (var-get milestone-id-nonce) u1))
      (project (unwrap! (get-project-info project-id) err-project-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-funded project) err-project-not-active)
    (asserts! (> allocated-amount u0) err-invalid-amount)
    
    (map-set project-milestones
      new-milestone-id
      {
        project-id: project-id,
        milestone-name: milestone-name,
        allocated-amount: allocated-amount,
        is-completed: false,
        completed-at: u0
      }
    )
    
    (var-set milestone-id-nonce new-milestone-id)
    (ok new-milestone-id)
  )
)

(define-public (complete-milestone (milestone-id uint))
  (let
    (
      (milestone (unwrap! (get-milestone-info milestone-id) err-milestone-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get is-completed milestone)) err-milestone-already-completed)
    
    (map-set project-milestones
      milestone-id
      (merge milestone
        {
          is-completed: true,
          completed-at: burn-block-height
        }
      )
    )
    
    (ok true)
  )
)

(define-public (deposit-revenue (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (var-set revenue-pool (+ (var-get revenue-pool) amount))
    (var-set total-revenue-collected (+ (var-get total-revenue-collected) amount))
    
    (ok amount)
  )
)

(define-public (claim-rewards)
  (let
    (
      (claimer tx-sender)
      (claimer-data (get-shareholder-info claimer))
      (pending (calculate-pending-rewards claimer))
    )
    (asserts! (> pending u0) err-no-rewards-available)
    (asserts! (>= (var-get revenue-pool) pending) err-insufficient-funds)
    (asserts! (>= (- burn-block-height (get last-contribution-block claimer-data)) withdrawal-lock-period) err-withdrawal-locked)
    
    (try! (as-contract (stx-transfer? pending tx-sender claimer)))
    
    (map-set shareholders
      claimer
      (merge claimer-data
        {
          rewards-claimed: (+ (get rewards-claimed claimer-data) pending),
          pending-rewards: u0
        }
      )
    )
    
    (var-set revenue-pool (- (var-get revenue-pool) pending))
    (var-set total-revenue-distributed (+ (var-get total-revenue-distributed) pending))
    
    (ok pending)
  )
)

(define-public (withdraw-shares (amount uint))
  (let
    (
      (withdrawer tx-sender)
      (withdrawer-data (get-shareholder-info withdrawer))
      (current-shares (get shares withdrawer-data))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= current-shares amount) err-insufficient-shares)
    (asserts! (>= (- burn-block-height (get last-contribution-block withdrawer-data)) withdrawal-lock-period) err-withdrawal-locked)
    
    (try! (as-contract (stx-transfer? amount tx-sender withdrawer)))
    
    (map-set shareholders
      withdrawer
      (merge withdrawer-data
        {
          shares: (- current-shares amount)
        }
      )
    )
    
    (var-set total-shares (- (var-get total-shares) amount))
    
    (ok amount)
  )
)

(define-public (deactivate-project (project-id uint))
  (let
    (
      (project (unwrap! (get-project-info project-id) err-project-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set infrastructure-projects
      project-id
      (merge project { is-active: false })
    )
    
    (ok true)
  )
)

;; title: telecom-infrastructure-fund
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

