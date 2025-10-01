;; mining-claim
;; Asteroid Mining Consortium - Decentralized space mining claims and resource distribution

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-MISSION-NOT-ACTIVE (err u105))
(define-constant ERR-MISSION-COMPLETED (err u106))
(define-constant ERR-INSUFFICIENT-FUNDING (err u107))
(define-constant ERR-CLAIM-EXPIRED (err u108))

;; data maps and vars
(define-map mining-claims
  { claim-id: uint }
  {
    owner: principal,
    asteroid-id: (string-ascii 50),
    coordinates: (string-ascii 100),
    estimated-resources: uint,
    claim-status: (string-ascii 20),
    expiry-block: uint,
    total-funding-required: uint,
    current-funding: uint,
    created-at: uint
  }
)

(define-map missions
  { mission-id: uint }
  {
    claim-id: uint,
    operator: principal,
    mission-type: (string-ascii 30),
    status: (string-ascii 20),
    start-block: uint,
    completion-block: (optional uint),
    extracted-resources: uint,
    mission-cost: uint
  }
)

(define-map investor-stakes
  { claim-id: uint, investor: principal }
  {
    stake-amount: uint,
    investment-block: uint,
    resource-tokens: uint,
    claimed-rewards: uint
  }
)

(define-map resource-tokens
  { claim-id: uint }
  {
    total-supply: uint,
    tokens-distributed: uint,
    token-name: (string-ascii 50),
    resource-type: (string-ascii 30)
  }
)

(define-map supply-chain-records
  { shipment-id: uint }
  {
    claim-id: uint,
    from-location: (string-ascii 50),
    to-location: (string-ascii 50),
    resource-amount: uint,
    shipment-status: (string-ascii 20),
    created-at: uint
  }
)

;; Global counters
(define-data-var next-claim-id uint u1)
(define-data-var next-mission-id uint u1)
(define-data-var next-shipment-id uint u1)
(define-data-var contract-balance uint u0)
(define-data-var total-claims uint u0)
(define-data-var total-active-missions uint u0)

;; private functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (get-claim-by-id (claim-id uint))
  (map-get? mining-claims { claim-id: claim-id })
)

(define-private (calculate-investor-share (stake-amount uint) (total-funding uint) (extracted-resources uint))
  (if (> total-funding u0)
    (/ (* stake-amount extracted-resources) total-funding)
    u0
  )
)

(define-private (update-contract-balance (amount uint) (add bool))
  (if add
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (if (>= (var-get contract-balance) amount)
      (var-set contract-balance (- (var-get contract-balance) amount))
      false
    )
  )
)

(define-private (is-claim-active (claim-id uint))
  (match (get-claim-by-id claim-id)
    claim (and 
            (is-eq (get claim-status claim) "active")
            (> (get expiry-block claim) block-height)
          )
    false
  )
)

;; public functions
(define-public (register-mining-claim 
    (asteroid-id (string-ascii 50))
    (coordinates (string-ascii 100))
    (estimated-resources uint)
    (funding-required uint)
    (claim-duration uint)
  )
  (let 
    (
      (claim-id (var-get next-claim-id))
      (expiry-block (+ block-height claim-duration))
    )
    (asserts! (> estimated-resources u0) ERR-INVALID-AMOUNT)
    (asserts! (> funding-required u0) ERR-INVALID-AMOUNT)
    (asserts! (> claim-duration u1000) ERR-INVALID-AMOUNT) ;; Minimum 1000 blocks
    
    (map-set mining-claims
      { claim-id: claim-id }
      {
        owner: tx-sender,
        asteroid-id: asteroid-id,
        coordinates: coordinates,
        estimated-resources: estimated-resources,
        claim-status: "pending",
        expiry-block: expiry-block,
        total-funding-required: funding-required,
        current-funding: u0,
        created-at: block-height
      }
    )
    
    ;; Initialize resource tokens for this claim
    (map-set resource-tokens
      { claim-id: claim-id }
      {
        total-supply: estimated-resources,
        tokens-distributed: u0,
        token-name: asteroid-id,
        resource-type: "rare-earth-minerals"
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (var-set total-claims (+ (var-get total-claims) u1))
    (ok claim-id)
  )
)

(define-public (invest-in-claim (claim-id uint) (investment-amount uint))
  (let 
    (
      (claim (unwrap! (get-claim-by-id claim-id) ERR-NOT-FOUND))
      (current-stake (default-to 
        { stake-amount: u0, investment-block: u0, resource-tokens: u0, claimed-rewards: u0 }
        (map-get? investor-stakes { claim-id: claim-id, investor: tx-sender })
      ))
    )
    (asserts! (> investment-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-claim-active claim-id) ERR-CLAIM-EXPIRED)
    (asserts! (< (get current-funding claim) (get total-funding-required claim)) ERR-MISSION-COMPLETED)
    
    ;; Update investor stake
    (map-set investor-stakes
      { claim-id: claim-id, investor: tx-sender }
      {
        stake-amount: (+ (get stake-amount current-stake) investment-amount),
        investment-block: block-height,
        resource-tokens: (get resource-tokens current-stake),
        claimed-rewards: (get claimed-rewards current-stake)
      }
    )
    
    ;; Update claim funding
    (map-set mining-claims
      { claim-id: claim-id }
      (merge claim { current-funding: (+ (get current-funding claim) investment-amount) })
    )
    
    ;; Check if fully funded and activate claim
    (if (>= (+ (get current-funding claim) investment-amount) (get total-funding-required claim))
      (map-set mining-claims
        { claim-id: claim-id }
        (merge claim { 
          claim-status: "active",
          current-funding: (+ (get current-funding claim) investment-amount)
        })
      )
      true
    )
    
    (update-contract-balance investment-amount true)
    (ok true)
  )
)

(define-public (create-mining-mission
    (claim-id uint)
    (mission-type (string-ascii 30))
    (mission-cost uint)
  )
  (let 
    (
      (mission-id (var-get next-mission-id))
      (claim (unwrap! (get-claim-by-id claim-id) ERR-NOT-FOUND))
    )
    (asserts! (is-claim-active claim-id) ERR-MISSION-NOT-ACTIVE)
    (asserts! (>= (get current-funding claim) mission-cost) ERR-INSUFFICIENT-FUNDING)
    (asserts! (or (is-eq (get owner claim) tx-sender) (is-contract-owner)) ERR-UNAUTHORIZED)
    
    (map-set missions
      { mission-id: mission-id }
      {
        claim-id: claim-id,
        operator: tx-sender,
        mission-type: mission-type,
        status: "active",
        start-block: block-height,
        completion-block: none,
        extracted-resources: u0,
        mission-cost: mission-cost
      }
    )
    
    (var-set next-mission-id (+ mission-id u1))
    (var-set total-active-missions (+ (var-get total-active-missions) u1))
    (update-contract-balance mission-cost false)
    (ok mission-id)
  )
)

(define-public (complete-mining-mission (mission-id uint) (extracted-amount uint))
  (let 
    (
      (mission (unwrap! (map-get? missions { mission-id: mission-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get operator mission) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status mission) "active") ERR-MISSION-COMPLETED)
    (asserts! (> extracted-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Update mission status
    (map-set missions
      { mission-id: mission-id }
      (merge mission {
        status: "completed",
        completion-block: (some block-height),
        extracted-resources: extracted-amount
      })
    )
    
    ;; Update resource tokens available
    (match (map-get? resource-tokens { claim-id: (get claim-id mission) })
      tokens (map-set resource-tokens
        { claim-id: (get claim-id mission) }
        (merge tokens { tokens-distributed: (+ (get tokens-distributed tokens) extracted-amount) })
      )
      false
    )
    
    (var-set total-active-missions (- (var-get total-active-missions) u1))
    (ok true)
  )
)

(define-public (distribute-resource-tokens (claim-id uint) (investor principal))
  (let 
    (
      (claim (unwrap! (get-claim-by-id claim-id) ERR-NOT-FOUND))
      (investor-stake (unwrap! 
        (map-get? investor-stakes { claim-id: claim-id, investor: investor })
        ERR-NOT-FOUND
      ))
      (tokens (unwrap! (map-get? resource-tokens { claim-id: claim-id }) ERR-NOT-FOUND))
      (share (calculate-investor-share 
        (get stake-amount investor-stake)
        (get current-funding claim)
        (get tokens-distributed tokens)
      ))
    )
    (asserts! (> share u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get claim-status claim) "active") ERR-MISSION-NOT-ACTIVE)
    
    ;; Update investor's resource tokens
    (map-set investor-stakes
      { claim-id: claim-id, investor: investor }
      (merge investor-stake { 
        resource-tokens: (+ (get resource-tokens investor-stake) share)
      })
    )
    
    (ok share)
  )
)

(define-public (create-supply-chain-shipment
    (claim-id uint)
    (from-location (string-ascii 50))
    (to-location (string-ascii 50))
    (resource-amount uint)
  )
  (let 
    (
      (shipment-id (var-get next-shipment-id))
      (claim (unwrap! (get-claim-by-id claim-id) ERR-NOT-FOUND))
    )
    (asserts! (or (is-eq (get owner claim) tx-sender) (is-contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> resource-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set supply-chain-records
      { shipment-id: shipment-id }
      {
        claim-id: claim-id,
        from-location: from-location,
        to-location: to-location,
        resource-amount: resource-amount,
        shipment-status: "in-transit",
        created-at: block-height
      }
    )
    
    (var-set next-shipment-id (+ shipment-id u1))
    (ok shipment-id)
  )
)

(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)))
  (let 
    (
      (shipment (unwrap! (map-get? supply-chain-records { shipment-id: shipment-id }) ERR-NOT-FOUND))
      (claim (unwrap! (get-claim-by-id (get claim-id shipment)) ERR-NOT-FOUND))
    )
    (asserts! (or (is-eq (get owner claim) tx-sender) (is-contract-owner)) ERR-UNAUTHORIZED)
    
    (map-set supply-chain-records
      { shipment-id: shipment-id }
      (merge shipment { shipment-status: new-status })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-claim-details (claim-id uint))
  (map-get? mining-claims { claim-id: claim-id })
)

(define-read-only (get-mission-details (mission-id uint))
  (map-get? missions { mission-id: mission-id })
)

(define-read-only (get-investor-stake (claim-id uint) (investor principal))
  (map-get? investor-stakes { claim-id: claim-id, investor: investor })
)

(define-read-only (get-resource-tokens-info (claim-id uint))
  (map-get? resource-tokens { claim-id: claim-id })
)

(define-read-only (get-shipment-details (shipment-id uint))
  (map-get? supply-chain-records { shipment-id: shipment-id })
)

(define-read-only (get-contract-stats)
  {
    total-claims: (var-get total-claims),
    total-active-missions: (var-get total-active-missions),
    contract-balance: (var-get contract-balance),
    next-claim-id: (var-get next-claim-id),
    next-mission-id: (var-get next-mission-id)
  }
)
