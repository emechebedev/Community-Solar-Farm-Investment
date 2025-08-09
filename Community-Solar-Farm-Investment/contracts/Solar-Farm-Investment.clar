;; Community Solar Farm Investment Contract
;; Enables fractional ownership of renewable energy projects
;; Version: 1.0.0

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-project-inactive (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-transfer-failed (err u106))
(define-constant err-project-exists (err u107))
(define-constant err-invalid-params (err u108))
(define-constant err-no-rewards (err u109))

;; Data structures
(define-map solar-projects 
  { project-id: uint }
  {
    name: (string-ascii 64),
    location: (string-ascii 128),
    total-capacity: uint,
    cost-per-share: uint,
    total-shares: uint,
    shares-sold: uint,
    energy-rate: uint,
    is-active: bool,
    created-at: uint,
    owner: principal
  }
)

(define-map user-shares
  { user: principal, project-id: uint }
  { 
    shares: uint,
    last-reward-claim: uint,
    total-invested: uint
  }
)

(define-map project-energy-production
  { project-id: uint, period: uint }
  {
    energy-produced: uint,
    revenue-generated: uint,
    timestamp: uint
  }
)

(define-map user-rewards
  { user: principal, project-id: uint }
  {
    total-earned: uint,
    pending-rewards: uint,
    last-calculation: uint
  }
)

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var platform-fee uint u250) ;; 2.5% in basis points
(define-data-var minimum-investment uint u1000000) ;; 1 STX in micro-STX

;; Public functions

;; Create a new solar farm project
(define-public (create-project 
  (name (string-ascii 64))
  (location (string-ascii 128))
  (total-capacity uint)
  (cost-per-share uint)
  (total-shares uint)
  (energy-rate uint))
  (let
    ((project-id (var-get next-project-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> total-capacity u0) err-invalid-params)
    (asserts! (> cost-per-share u0) err-invalid-params)
    (asserts! (> total-shares u0) err-invalid-params)
    (asserts! (> energy-rate u0) err-invalid-params)
    (asserts! (is-none (map-get? solar-projects { project-id: project-id })) err-project-exists)
    
    (map-set solar-projects
      { project-id: project-id }
      {
        name: name,
        location: location,
        total-capacity: total-capacity,
        cost-per-share: cost-per-share,
        total-shares: total-shares,
        shares-sold: u0,
        energy-rate: energy-rate,
        is-active: true,
        created-at: block-height,
        owner: tx-sender
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Purchase shares in a solar project
(define-public (purchase-shares (project-id uint) (shares uint))
  (let
    ((project (unwrap! (map-get? solar-projects { project-id: project-id }) err-not-found))
     (investment-amount (* shares (get cost-per-share project)))
     (current-shares (default-to u0 (get shares (map-get? user-shares { user: tx-sender, project-id: project-id }))))
     (current-investment (default-to u0 (get total-invested (map-get? user-shares { user: tx-sender, project-id: project-id })))))
    
    (asserts! (get is-active project) err-project-inactive)
    (asserts! (> shares u0) err-invalid-amount)
    (asserts! (>= investment-amount (var-get minimum-investment)) err-invalid-amount)
    (asserts! (<= (+ (get shares-sold project) shares) (get total-shares project)) err-insufficient-balance)
    
    ;; Transfer STX from user to contract
    (try! (stx-transfer? investment-amount tx-sender (as-contract tx-sender)))
    
    ;; Update project shares sold
    (map-set solar-projects
      { project-id: project-id }
      (merge project { shares-sold: (+ (get shares-sold project) shares) })
    )
    
    ;; Update user shares
    (map-set user-shares
      { user: tx-sender, project-id: project-id }
      {
        shares: (+ current-shares shares),
        last-reward-claim: block-height,
        total-invested: (+ current-investment investment-amount)
      }
    )
    
    ;; Initialize user rewards if first purchase
    (if (is-eq current-shares u0)
      (map-set user-rewards
        { user: tx-sender, project-id: project-id }
        {
          total-earned: u0,
          pending-rewards: u0,
          last-calculation: block-height
        }
      )
      true
    )
    
    (ok shares)
  )
)

;; Record energy production and revenue
(define-public (record-energy-production 
  (project-id uint) 
  (period uint)
  (energy-produced uint)
  (revenue-generated uint))
  (let
    ((project (unwrap! (map-get? solar-projects { project-id: project-id }) err-not-found)))
    
    (asserts! (is-eq tx-sender (get owner project)) err-unauthorized)
    (asserts! (get is-active project) err-project-inactive)
    (asserts! (> energy-produced u0) err-invalid-params)
    (asserts! (> revenue-generated u0) err-invalid-params)
    
    (map-set project-energy-production
      { project-id: project-id, period: period }
      {
        energy-produced: energy-produced,
        revenue-generated: revenue-generated,
        timestamp: block-height
      }
    )
    
    (ok true)
  )
)

;; Calculate and update rewards for a user
(define-public (calculate-rewards (user principal) (project-id uint))
  (let
    ((project (unwrap! (map-get? solar-projects { project-id: project-id }) err-not-found))
     (user-data (unwrap! (map-get? user-shares { user: user, project-id: project-id }) err-not-found))
     (current-rewards (default-to 
       { total-earned: u0, pending-rewards: u0, last-calculation: block-height }
       (map-get? user-rewards { user: user, project-id: project-id })))
     (user-share-percentage (/ (* (get shares user-data) u10000) (get total-shares project)))
     (production-data (map-get? project-energy-production { project-id: project-id, period: u1 })))
    
    (match production-data
      some-production
      (let
        ((revenue (get revenue-generated some-production))
         (platform-fee-amount (/ (* revenue (var-get platform-fee)) u10000))
         (net-revenue (- revenue platform-fee-amount))
         (user-reward (/ (* net-revenue user-share-percentage) u10000)))
        
        (map-set user-rewards
          { user: user, project-id: project-id }
          {
            total-earned: (+ (get total-earned current-rewards) user-reward),
            pending-rewards: (+ (get pending-rewards current-rewards) user-reward),
            last-calculation: block-height
          }
        )
        (ok user-reward)
      )
      (ok u0)
    )
  )
)

;; Claim pending rewards
(define-public (claim-rewards (project-id uint))
  (let
    ((rewards-data (unwrap! (map-get? user-rewards { user: tx-sender, project-id: project-id }) err-not-found))
     (pending-amount (get pending-rewards rewards-data)))
    
    (asserts! (> pending-amount u0) err-no-rewards)
    
    ;; Transfer rewards to user
    (try! (as-contract (stx-transfer? pending-amount tx-sender tx-sender)))
    
    ;; Update rewards data
    (map-set user-rewards
      { user: tx-sender, project-id: project-id }
      (merge rewards-data { 
        pending-rewards: u0,
        last-calculation: block-height
      })
    )
    
    (ok pending-amount)
  )
)

;; Transfer shares between users
(define-public (transfer-shares (to principal) (project-id uint) (shares uint))
  (let
    ((sender-data (unwrap! (map-get? user-shares { user: tx-sender, project-id: project-id }) err-not-found))
     (receiver-data (default-to 
       { shares: u0, last-reward-claim: block-height, total-invested: u0 }
       (map-get? user-shares { user: to, project-id: project-id }))))
    
    (asserts! (>= (get shares sender-data) shares) err-insufficient-balance)
    (asserts! (> shares u0) err-invalid-amount)
    
    ;; Update sender shares
    (map-set user-shares
      { user: tx-sender, project-id: project-id }
      (merge sender-data { shares: (- (get shares sender-data) shares) })
    )
    
    ;; Update receiver shares
    (map-set user-shares
      { user: to, project-id: project-id }
      (merge receiver-data { shares: (+ (get shares receiver-data) shares) })
    )
    
    (ok true)
  )
)

;; Admin function to deactivate a project
(define-public (deactivate-project (project-id uint))
  (let
    ((project (unwrap! (map-get? solar-projects { project-id: project-id }) err-not-found)))
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set solar-projects
      { project-id: project-id }
      (merge project { is-active: false })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? solar-projects { project-id: project-id })
)

;; Get user shares in a project
(define-read-only (get-user-shares (user principal) (project-id uint))
  (map-get? user-shares { user: user, project-id: project-id })
)

;; Get user rewards
(define-read-only (get-user-rewards (user principal) (project-id uint))
  (map-get? user-rewards { user: user, project-id: project-id })
)

;; Get energy production data
(define-read-only (get-energy-production (project-id uint) (period uint))
  (map-get? project-energy-production { project-id: project-id, period: period })
)

;; Get contract info
(define-read-only (get-contract-info)
  {
    next-project-id: (var-get next-project-id),
    platform-fee: (var-get platform-fee),
    minimum-investment: (var-get minimum-investment),
    contract-owner: contract-owner
  }
)