;; Reforestation Impact Tracking Smart Contract
;; Monitor and reward tree planting with verifiable satellite data

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_PROJECT (err u101))
(define-constant ERR_INVALID_COORDINATES (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_PROJECT_ALREADY_EXISTS (err u104))
(define-constant ERR_VERIFICATION_FAILED (err u105))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u106))
(define-constant ERR_PROJECT_NOT_VERIFIED (err u107))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var reward-per-tree uint u1000000) ;; 1 STX per tree (in microSTX)
(define-data-var oracle-address principal CONTRACT_OWNER)
(define-data-var total-trees-planted uint u0)
(define-data-var total-rewards-distributed uint u0)

;; Data Maps
(define-map reforestation-projects
  { project-id: uint }
  {
    planter: principal,
    latitude: int,
    longitude: int,
    planned-trees: uint,
    verified-trees: uint,
    timestamp: uint,
    satellite-hash: (optional (buff 32)),
    status: (string-ascii 20),
    reward-claimed: bool
  }
)

(define-map planter-stats
  { planter: principal }
  {
    total-projects: uint,
    total-trees-planted: uint,
    total-rewards-earned: uint,
    reputation-score: uint
  }
)

(define-map satellite-verifications
  { verification-id: uint }
  {
    project-id: uint,
    satellite-hash: (buff 32),
    tree-count: uint,
    verification-timestamp: uint,
    oracle: principal,
    confidence-score: uint
  }
)

;; Private Functions
(define-private (is-valid-coordinates (lat int) (lng int))
  (and
    (>= lat -900000) ;; -90.0000 degrees
    (<= lat 900000)  ;; 90.0000 degrees
    (>= lng -1800000) ;; -180.0000 degrees
    (<= lng 1800000)  ;; 180.0000 degrees
  )
)

(define-private (calculate-reward (tree-count uint))
  (* tree-count (var-get reward-per-tree))
)

(define-private (update-planter-stats (planter principal) (trees uint) (reward uint))
  (let (
    (current-stats (default-to 
      { total-projects: u0, total-trees-planted: u0, total-rewards-earned: u0, reputation-score: u0 }
      (map-get? planter-stats { planter: planter })
    ))
  )
    (map-set planter-stats
      { planter: planter }
      {
        total-projects: (+ (get total-projects current-stats) u1),
        total-trees-planted: (+ (get total-trees-planted current-stats) trees),
        total-rewards-earned: (+ (get total-rewards-earned current-stats) reward),
        reputation-score: (+ (get reputation-score current-stats) (/ trees u10))
      }
    )
  )
)

;; Public Functions

;; Initialize a new reforestation project
(define-public (create-project (latitude int) (longitude int) (planned-trees uint))
  (let (
    (project-id (var-get next-project-id))
  )
    (asserts! (is-valid-coordinates latitude longitude) ERR_INVALID_COORDINATES)
    (asserts! (> planned-trees u0) ERR_INVALID_PROJECT)
    
    (map-set reforestation-projects
      { project-id: project-id }
      {
        planter: tx-sender,
        latitude: latitude,
        longitude: longitude,
        planned-trees: planned-trees,
        verified-trees: u0,
        timestamp: block-height,
        satellite-hash: none,
        status: "pending",
        reward-claimed: false
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Oracle function to verify satellite data
(define-public (verify-satellite-data 
  (project-id uint) 
  (satellite-hash (buff 32)) 
  (verified-tree-count uint)
  (confidence-score uint)
)
  (let (
    (project (unwrap! (map-get? reforestation-projects { project-id: project-id }) ERR_INVALID_PROJECT))
    (verification-id (var-get next-project-id))
  )
    (asserts! (is-eq tx-sender (var-get oracle-address)) ERR_UNAUTHORIZED)
    (asserts! (>= confidence-score u70) ERR_VERIFICATION_FAILED) ;; Minimum 70% confidence
    
    ;; Record satellite verification
    (map-set satellite-verifications
      { verification-id: verification-id }
      {
        project-id: project-id,
        satellite-hash: satellite-hash,
        tree-count: verified-tree-count,
        verification-timestamp: block-height,
        oracle: tx-sender,
        confidence-score: confidence-score
      }
    )
    
    ;; Update project with verification data
    (map-set reforestation-projects
      { project-id: project-id }
      (merge project {
        verified-trees: verified-tree-count,
        satellite-hash: (some satellite-hash),
        status: "verified"
      })
    )
    
    ;; Update global statistics
    (var-set total-trees-planted (+ (var-get total-trees-planted) verified-tree-count))
    
    (ok true)
  )
)

;; Claim rewards for verified tree planting
(define-public (claim-reward (project-id uint))
  (let (
    (project (unwrap! (map-get? reforestation-projects { project-id: project-id }) ERR_INVALID_PROJECT))
    (reward-amount (calculate-reward (get verified-trees project)))
  )
    (asserts! (is-eq tx-sender (get planter project)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) "verified") ERR_PROJECT_NOT_VERIFIED)
    (asserts! (not (get reward-claimed project)) ERR_REWARD_ALREADY_CLAIMED)
    (asserts! (> (get verified-trees project) u0) ERR_VERIFICATION_FAILED)
    
    ;; Transfer reward to planter
    (try! (stx-transfer? reward-amount (as-contract tx-sender) tx-sender))
    
    ;; Mark reward as claimed
    (map-set reforestation-projects
      { project-id: project-id }
      (merge project { reward-claimed: true })
    )
    
    ;; Update planter statistics
    (update-planter-stats tx-sender (get verified-trees project) reward-amount)
    
    ;; Update global statistics
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
    
    (ok reward-amount)
  )
)

;; Fund the contract for rewards
(define-public (fund-contract (amount uint))
  (stx-transfer? amount tx-sender (as-contract tx-sender))
)

;; Admin function to set oracle address
(define-public (set-oracle-address (new-oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set oracle-address new-oracle)
    (ok true)
  )
)

;; Admin function to set reward per tree
(define-public (set-reward-per-tree (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set reward-per-tree new-reward)
    (ok true)
  )
)

;; Read-only Functions

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? reforestation-projects { project-id: project-id })
)

;; Get planter statistics
(define-read-only (get-planter-stats (planter principal))
  (map-get? planter-stats { planter: planter })
)

;; Get satellite verification details
(define-read-only (get-verification (verification-id uint))
  (map-get? satellite-verifications { verification-id: verification-id })
)

;; Get global statistics
(define-read-only (get-global-stats)
  {
    total-projects: (- (var-get next-project-id) u1),
    total-trees-planted: (var-get total-trees-planted),
    total-rewards-distributed: (var-get total-rewards-distributed),
    reward-per-tree: (var-get reward-per-tree),
    oracle-address: (var-get oracle-address)
  }
)

;; Get contract balance
(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

;; Check if project is eligible for reward
(define-read-only (is-eligible-for-reward (project-id uint))
  (match (map-get? reforestation-projects { project-id: project-id })
    project (and 
      (is-eq (get status project) "verified")
      (not (get reward-claimed project))
      (> (get verified-trees project) u0)
    )
    false
  )
)

;; Calculate potential reward for a project
(define-read-only (calculate-project-reward (project-id uint))
  (match (map-get? reforestation-projects { project-id: project-id })
    project (ok (calculate-reward (get verified-trees project)))
    ERR_INVALID_PROJECT
  )
)