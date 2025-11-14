(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_FARMER_NOT_FOUND (err u101))
(define-constant ERR_FARMER_ALREADY_EXISTS (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_YIELD (err u104))
(define-constant ERR_SENSOR_NOT_FOUND (err u105))
(define-constant ERR_ALREADY_CLAIMED (err u106))
(define-constant ERR_INVALID_AMOUNT (err u107))

(define-constant ERR_INVALID_VOTE (err u108))
(define-constant ERR_SELF_VOTE (err u109))
(define-constant ERR_ALREADY_VOTED (err u110))
(define-constant ERR_VOTER_NOT_VERIFIED (err u111))
(define-constant MIN_VOTES_FOR_REPUTATION u3)

(define-constant ERR_POLICY_NOT_FOUND (err u112))
(define-constant ERR_CLAIM_ALREADY_FILED (err u113))
(define-constant ERR_POLICY_EXPIRED (err u114))
(define-constant ERR_INSUFFICIENT_COVERAGE (err u115))
(define-constant INSURANCE_PREMIUM_RATE u5)
(define-constant CLAIM_PROCESSING_BLOCKS u144)

(define-constant ERR_EQUIPMENT_NOT_FOUND (err u116))
(define-constant ERR_EQUIPMENT_NOT_AVAILABLE (err u117))
(define-constant ERR_EQUIPMENT_ALREADY_RENTED (err u118))
(define-constant ERR_NOT_EQUIPMENT_OWNER (err u119))
(define-constant ERR_NO_ACTIVE_RENTAL (err u120))
(define-constant MIN_RENTAL_RATE u1000)

(define-constant ERR_POOL_NOT_FOUND (err u121))
(define-constant ERR_NOT_POOL_MEMBER (err u122))
(define-constant ERR_POOL_VOTING_ENDED (err u123))
(define-constant ERR_ALREADY_POOL_MEMBER (err u124))
(define-constant MIN_POOL_CONTRIBUTION u5000000)

(define-data-var contract-balance uint u0)
(define-data-var total-farmers uint u0)
(define-data-var total-subsidies-paid uint u0)

(define-map farmers
  { farmer-id: principal }
  {
    name: (string-ascii 50),
    farm-size: uint,
    crop-type: (string-ascii 30),
    verified: bool,
    total-received: uint,
    last-claim-block: uint
  }
)

(define-map yield-data
  { farmer-id: principal, season: uint }
  {
    reported-yield: uint,
    verified-yield: uint,
    timestamp: uint,
    verified: bool
  }
)

(define-map sensor-data
  { sensor-id: uint }
  {
    farmer-id: principal,
    temperature: uint,
    humidity: uint,
    soil-moisture: uint,
    timestamp: uint,
    active: bool
  }
)

(define-map subsidy-claims
  { farmer-id: principal, season: uint }
  {
    amount: uint,
    claimed: bool,
    claim-block: uint
  }
)

(define-data-var next-sensor-id uint u1)

(define-public (register-farmer (name (string-ascii 50)) (farm-size uint) (crop-type (string-ascii 30)))
  (let ((farmer-id tx-sender))
    (asserts! (is-none (map-get? farmers { farmer-id: farmer-id })) ERR_FARMER_ALREADY_EXISTS)
    (map-set farmers
      { farmer-id: farmer-id }
      {
        name: name,
        farm-size: farm-size,
        crop-type: crop-type,
        verified: false,
        total-received: u0,
        last-claim-block: u0
      }
    )
    (var-set total-farmers (+ (var-get total-farmers) u1))
    (ok farmer-id)
  )
)

(define-public (verify-farmer (farmer-id principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? farmers { farmer-id: farmer-id })
      farmer-data
      (begin
        (map-set farmers
          { farmer-id: farmer-id }
          (merge farmer-data { verified: true })
        )
        (ok true)
      )
      ERR_FARMER_NOT_FOUND
    )
  )
)

(define-public (add-funds)
  (let ((amount (stx-get-balance tx-sender)))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok amount)
  )
)

(define-public (submit-yield-data (season uint) (reported-yield uint))
  (let ((farmer-id tx-sender))
    (asserts! (> reported-yield u0) ERR_INVALID_YIELD)
    (match (map-get? farmers { farmer-id: farmer-id })
      farmer-data
      (begin
        (asserts! (get verified farmer-data) ERR_UNAUTHORIZED)
        (map-set yield-data
          { farmer-id: farmer-id, season: season }
          {
            reported-yield: reported-yield,
            verified-yield: u0,
            timestamp: stacks-block-height,
            verified: false
          }
        )
        (ok true)
      )
      ERR_FARMER_NOT_FOUND
    )
  )
)

(define-public (verify-yield-data (farmer-id principal) (season uint) (verified-yield uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? yield-data { farmer-id: farmer-id, season: season })
      yield-info
      (begin
        (map-set yield-data
          { farmer-id: farmer-id, season: season }
          (merge yield-info { verified-yield: verified-yield, verified: true })
        )
        (let ((subsidy-amount (calculate-subsidy verified-yield)))
          (map-set subsidy-claims
            { farmer-id: farmer-id, season: season }
            {
              amount: subsidy-amount,
              claimed: false,
              claim-block: stacks-block-height
            }
          )
        )
        (ok verified-yield)
      )
      ERR_INVALID_YIELD
    )
  )
)

(define-public (register-sensor (farmer-id principal))
  (let ((sensor-id (var-get next-sensor-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? farmers { farmer-id: farmer-id })
      farmer-data
      (begin
        (map-set sensor-data
          { sensor-id: sensor-id }
          {
            farmer-id: farmer-id,
            temperature: u0,
            humidity: u0,
            soil-moisture: u0,
            timestamp: u0,
            active: true
          }
        )
        (var-set next-sensor-id (+ sensor-id u1))
        (ok sensor-id)
      )
      ERR_FARMER_NOT_FOUND
    )
  )
)

(define-public (update-sensor-data (sensor-id uint) (temperature uint) (humidity uint) (soil-moisture uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? sensor-data { sensor-id: sensor-id })
      sensor-info
      (begin
        (map-set sensor-data
          { sensor-id: sensor-id }
          (merge sensor-info {
            temperature: temperature,
            humidity: humidity,
            soil-moisture: soil-moisture,
            timestamp: stacks-block-height
          })
        )
        (ok true)
      )
      ERR_SENSOR_NOT_FOUND
    )
  )
)

(define-public (claim-subsidy (season uint))
  (let ((farmer-id tx-sender))
    (match (map-get? subsidy-claims { farmer-id: farmer-id, season: season })
      claim-data
      (begin
        (asserts! (not (get claimed claim-data)) ERR_ALREADY_CLAIMED)
        (let ((amount (get amount claim-data)))
          (asserts! (<= amount (var-get contract-balance)) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? amount tx-sender farmer-id)))
          (map-set subsidy-claims
            { farmer-id: farmer-id, season: season }
            (merge claim-data { claimed: true, claim-block: stacks-block-height })
          )
          (match (map-get? farmers { farmer-id: farmer-id })
            farmer-data
            (begin
              (map-set farmers
                { farmer-id: farmer-id }
                (merge farmer-data {
                  total-received: (+ (get total-received farmer-data) amount),
                  last-claim-block: stacks-block-height
                })
              )
              (var-set contract-balance (- (var-get contract-balance) amount))
              (var-set total-subsidies-paid (+ (var-get total-subsidies-paid) amount))
              (ok amount)
            )
            ERR_FARMER_NOT_FOUND
          )
        )
      )
      ERR_FARMER_NOT_FOUND
    )
  )
)
(define-private (calculate-subsidy (yield uint))
  (let ((base-rate u1000))
    (if (<= yield u100)
      (* yield base-rate)
      (if (<= yield u500)
        (* yield (* base-rate u2))
        (* yield (* base-rate u3))
      )
    )
  )
)

(define-read-only (get-farmer-info (farmer-id principal))
  (map-get? farmers { farmer-id: farmer-id })
)

(define-read-only (get-yield-data (farmer-id principal) (season uint))
  (map-get? yield-data { farmer-id: farmer-id, season: season })
)

(define-read-only (get-sensor-data (sensor-id uint))
  (map-get? sensor-data { sensor-id: sensor-id })
)

(define-read-only (get-subsidy-claim (farmer-id principal) (season uint))
  (map-get? subsidy-claims { farmer-id: farmer-id, season: season })
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (get-total-farmers)
  (var-get total-farmers)
)

(define-read-only (get-total-subsidies-paid)
  (var-get total-subsidies-paid)
)

(define-read-only (is-farmer-verified (farmer-id principal))
  (match (map-get? farmers { farmer-id: farmer-id })
    farmer-data (get verified farmer-data)
    false
  )
)

(define-read-only (calculate-potential-subsidy (yield uint))
  (calculate-subsidy yield)
)

(define-constant PERFORMANCE_WEIGHT_ACCURACY u40)
(define-constant PERFORMANCE_WEIGHT_CONSISTENCY u35)
(define-constant PERFORMANCE_WEIGHT_CLAIMS u25)
(define-constant MIN_REPORTS_FOR_RATING u3)

(define-map performance-ratings
  { farmer-id: principal }
  {
    accuracy-score: uint,
    consistency-score: uint,
    claims-score: uint,
    total-reports: uint,
    accurate-reports: uint,
    consecutive-seasons: uint,
    last-rating-update: uint,
    performance-score: uint
  }
)

(define-public (update-performance-rating (farmer-id principal) (season uint) (accuracy-bonus bool))
  (let ((current-rating (default-to 
          {
            accuracy-score: u50,
            consistency-score: u50,
            claims-score: u50,
            total-reports: u0,
            accurate-reports: u0,
            consecutive-seasons: u0,
            last-rating-update: u0,
            performance-score: u50
          }
          (map-get? performance-ratings { farmer-id: farmer-id }))))
    (let ((new-total-reports (+ (get total-reports current-rating) u1))
          (new-accurate-reports (if accuracy-bonus 
            (+ (get accurate-reports current-rating) u1)
            (get accurate-reports current-rating)))
          (new-consecutive-seasons (if (is-eq (get last-rating-update current-rating) (- season u1))
            (+ (get consecutive-seasons current-rating) u1)
            u1)))
      (let ((accuracy-score (if (>= new-total-reports MIN_REPORTS_FOR_RATING)
              (/ (* new-accurate-reports u100) new-total-reports)
              u50))
            (consistency-score (if (>= (* new-consecutive-seasons u10) u100) 
                                u100 
                                (* new-consecutive-seasons u10)))
            (claims-score (calculate-claims-score farmer-id)))
        (let ((performance-score (/ (+ (* accuracy-score PERFORMANCE_WEIGHT_ACCURACY)
                                      (* consistency-score PERFORMANCE_WEIGHT_CONSISTENCY)
                                      (* claims-score PERFORMANCE_WEIGHT_CLAIMS))
                                   u100)))
          (map-set performance-ratings
            { farmer-id: farmer-id }
            {
              accuracy-score: accuracy-score,
              consistency-score: consistency-score,
              claims-score: claims-score,
              total-reports: new-total-reports,
              accurate-reports: new-accurate-reports,
              consecutive-seasons: new-consecutive-seasons,
              last-rating-update: season,
              performance-score: performance-score
            })
          (ok performance-score)))))
  )
(define-private (calculate-claims-score (farmer-id principal))
  (match (map-get? farmers { farmer-id: farmer-id })
    farmer-data
    (if (> (get total-received farmer-data) u0)
      (let ((claim-frequency (/ (get total-received farmer-data) u1000)))
        (if (> (+ u30 (* claim-frequency u10)) u100)
          u100
          (+ u30 (* claim-frequency u10))))
      u30)
    u0)
)

(define-private (calculate-enhanced-subsidy (base-yield uint) (farmer-id principal))
  (let ((base-subsidy (calculate-subsidy base-yield)))
    (match (map-get? performance-ratings { farmer-id: farmer-id })
      rating-data
      (let ((performance-score (get performance-score rating-data)))
        (if (>= performance-score u75)
          (+ base-subsidy (/ (* base-subsidy u20) u100))
          (if (>= performance-score u50)
            base-subsidy
            (- base-subsidy (/ (* base-subsidy u10) u100)))))
      base-subsidy))
)

(define-read-only (get-farmer-performance (farmer-id principal))
  (map-get? performance-ratings { farmer-id: farmer-id })
)

(define-read-only (get-performance-multiplier (farmer-id principal))
  (match (map-get? performance-ratings { farmer-id: farmer-id })
    rating-data
    (let ((score (get performance-score rating-data)))
      (if (>= score u75) u120
        (if (>= score u50) u100 u90)))
    u100)
)

(define-map farmer-reputation
  { farmer-id: principal }
  {
    positive-votes: uint,
    negative-votes: uint,
    total-votes: uint,
    reputation-score: uint,
    last-updated: uint
  }
)

(define-map voting-records
  { voter-id: principal, target-id: principal }
  {
    vote-type: bool,
    vote-block: uint,
    can-revote: bool
  }
)

(define-public (cast-reputation-vote (target-farmer principal) (positive-vote bool))
  (let ((voter-id tx-sender))
    (asserts! (not (is-eq voter-id target-farmer)) ERR_SELF_VOTE)
    (asserts! (is-farmer-verified voter-id) ERR_VOTER_NOT_VERIFIED)
    (asserts! (is-farmer-verified target-farmer) ERR_FARMER_NOT_FOUND)
    (asserts! (is-none (map-get? voting-records { voter-id: voter-id, target-id: target-farmer })) 
              ERR_ALREADY_VOTED)
    
    (let ((current-rep (default-to 
            { positive-votes: u0, negative-votes: u0, total-votes: u0, 
              reputation-score: u50, last-updated: u0 }
            (map-get? farmer-reputation { farmer-id: target-farmer }))))
      
      (let ((new-positive (if positive-vote 
                            (+ (get positive-votes current-rep) u1)
                            (get positive-votes current-rep)))
            (new-negative (if positive-vote 
                            (get negative-votes current-rep)
                            (+ (get negative-votes current-rep) u1)))
            (new-total (+ (get total-votes current-rep) u1)))
        
        (let ((new-score (if (>= new-total MIN_VOTES_FOR_REPUTATION)
                           (/ (* new-positive u100) new-total)
                           u50)))
          
          (map-set farmer-reputation
            { farmer-id: target-farmer }
            {
              positive-votes: new-positive,
              negative-votes: new-negative,
              total-votes: new-total,
              reputation-score: new-score,
              last-updated: stacks-block-height
            })
          
          (map-set voting-records
            { voter-id: voter-id, target-id: target-farmer }
            {
              vote-type: positive-vote,
              vote-block: stacks-block-height,
              can-revote: false
            })
          
          (ok new-score))))
  )
)

(define-read-only (get-farmer-reputation (farmer-id principal))
  (map-get? farmer-reputation { farmer-id: farmer-id })
)

(define-read-only (get-voting-record (voter-id principal) (target-id principal))
  (map-get? voting-records { voter-id: voter-id, target-id: target-id })
)

(define-read-only (calculate-reputation-bonus (farmer-id principal))
  (match (map-get? farmer-reputation { farmer-id: farmer-id })
    rep-data
    (let ((score (get reputation-score rep-data)))
      (if (>= score u80) u15
        (if (>= score u60) u10
          (if (<= score u30) (- u0 u5) u0))))
    u0)
)


(define-map insurance-policies
  { policy-id: uint }
  {
    farmer-id: principal,
    coverage-amount: uint,
    premium-paid: uint,
    start-block: uint,
    end-block: uint,
    active: bool
  }
)

(define-map insurance-claims
  { farmer-id: principal, policy-id: uint }
  {
    claim-amount: uint,
    filed-block: uint,
    evidence-sensor-id: uint,
    processed: bool,
    approved: bool
  }
)

(define-data-var next-policy-id uint u1)

(define-public (purchase-crop-insurance (coverage-amount uint) (duration-blocks uint))
  (let ((farmer-id tx-sender)
        (policy-id (var-get next-policy-id))
        (premium (* coverage-amount INSURANCE_PREMIUM_RATE))
        (premium-cost (/ premium u100)))
    (asserts! (is-farmer-verified farmer-id) ERR_FARMER_NOT_FOUND)
    (asserts! (>= (stx-get-balance farmer-id) premium-cost) ERR_INSUFFICIENT_FUNDS)
    (try! (stx-transfer? premium-cost farmer-id (as-contract tx-sender)))
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        farmer-id: farmer-id,
        coverage-amount: coverage-amount,
        premium-paid: premium-cost,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        active: true
      })
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)))

(define-public (file-insurance-claim (policy-id uint) (claim-amount uint) (sensor-id uint))
  (let ((farmer-id tx-sender))
    (match (map-get? insurance-policies { policy-id: policy-id })
      policy-data
      (begin
        (asserts! (is-eq farmer-id (get farmer-id policy-data)) ERR_UNAUTHORIZED)
        (asserts! (get active policy-data) ERR_POLICY_EXPIRED)
        (asserts! (<= stacks-block-height (get end-block policy-data)) ERR_POLICY_EXPIRED)
        (asserts! (<= claim-amount (get coverage-amount policy-data)) ERR_INSUFFICIENT_COVERAGE)
        (asserts! (is-none (map-get? insurance-claims { farmer-id: farmer-id, policy-id: policy-id })) 
                  ERR_CLAIM_ALREADY_FILED)
        (map-set insurance-claims
          { farmer-id: farmer-id, policy-id: policy-id }
          {
            claim-amount: claim-amount,
            filed-block: stacks-block-height,
            evidence-sensor-id: sensor-id,
            processed: false,
            approved: false
          })
        (ok true))
      ERR_POLICY_NOT_FOUND)))

(define-public (process-insurance-claim (farmer-id principal) (policy-id uint) (approve bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? insurance-claims { farmer-id: farmer-id, policy-id: policy-id })
      claim-data
      (let ((claim-amount (get claim-amount claim-data)))
        (map-set insurance-claims
          { farmer-id: farmer-id, policy-id: policy-id }
          (merge claim-data { processed: true, approved: approve }))
        (if approve
          (begin
            (try! (as-contract (stx-transfer? claim-amount tx-sender farmer-id)))
            (ok claim-amount))
          (ok u0)))
      ERR_CLAIM_ALREADY_FILED)))

(define-read-only (get-insurance-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id }))

(define-read-only (get-insurance-claim (farmer-id principal) (policy-id uint))
  (map-get? insurance-claims { farmer-id: farmer-id, policy-id: policy-id }))

(define-map equipment-registry
  { equipment-id: uint }
  {
    owner-id: principal,
    equipment-type: (string-ascii 30),
    daily-rate: uint,
    available: bool,
    total-rentals: uint,
    total-earned: uint
  }
)

(define-map rental-records
  { equipment-id: uint, renter-id: principal }
  {
    start-block: uint,
    rental-rate: uint,
    deposit-paid: uint,
    active: bool
  }
)

(define-data-var next-equipment-id uint u1)

(define-public (list-equipment (equipment-type (string-ascii 30)) (daily-rate uint))
  (let ((equipment-id (var-get next-equipment-id))
        (owner-id tx-sender))
    (asserts! (is-farmer-verified owner-id) ERR_FARMER_NOT_FOUND)
    (asserts! (>= daily-rate MIN_RENTAL_RATE) ERR_INVALID_AMOUNT)
    (map-set equipment-registry
      { equipment-id: equipment-id }
      {
        owner-id: owner-id,
        equipment-type: equipment-type,
        daily-rate: daily-rate,
        available: true,
        total-rentals: u0,
        total-earned: u0
      })
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)))

(define-public (rent-equipment (equipment-id uint) (rental-days uint))
  (let ((renter-id tx-sender))
    (asserts! (is-farmer-verified renter-id) ERR_FARMER_NOT_FOUND)
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-data
      (let ((rental-cost (* (get daily-rate equipment-data) rental-days))
            (deposit (* rental-cost u2)))
        (asserts! (get available equipment-data) ERR_EQUIPMENT_NOT_AVAILABLE)
        (asserts! (not (is-eq renter-id (get owner-id equipment-data))) ERR_UNAUTHORIZED)
        (try! (stx-transfer? deposit renter-id (get owner-id equipment-data)))
        (map-set equipment-registry
          { equipment-id: equipment-id }
          (merge equipment-data { available: false }))
        (map-set rental-records
          { equipment-id: equipment-id, renter-id: renter-id }
          {
            start-block: stacks-block-height,
            rental-rate: (get daily-rate equipment-data),
            deposit-paid: deposit,
            active: true
          })
        (ok rental-cost))
      ERR_EQUIPMENT_NOT_FOUND)))

(define-public (return-equipment (equipment-id uint))
  (let ((renter-id tx-sender))
    (match (map-get? rental-records { equipment-id: equipment-id, renter-id: renter-id })
      rental-data
      (begin
        (asserts! (get active rental-data) ERR_NO_ACTIVE_RENTAL)
        (match (map-get? equipment-registry { equipment-id: equipment-id })
          equipment-data
          (let ((refund-amount (/ (get deposit-paid rental-data) u2)))
            (try! (stx-transfer? refund-amount (get owner-id equipment-data) renter-id))
            (map-set equipment-registry
              { equipment-id: equipment-id }
              (merge equipment-data {
                available: true,
                total-rentals: (+ (get total-rentals equipment-data) u1),
                total-earned: (+ (get total-earned equipment-data) (- (get deposit-paid rental-data) refund-amount))
              }))
            (map-set rental-records
              { equipment-id: equipment-id, renter-id: renter-id }
              (merge rental-data { active: false }))
            (ok true))
          ERR_EQUIPMENT_NOT_FOUND))
      ERR_NO_ACTIVE_RENTAL)))

(define-public (delist-equipment (equipment-id uint))
  (let ((owner-id tx-sender))
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-data
      (begin
        (asserts! (is-eq owner-id (get owner-id equipment-data)) ERR_NOT_EQUIPMENT_OWNER)
        (asserts! (get available equipment-data) ERR_EQUIPMENT_ALREADY_RENTED)
        (map-delete equipment-registry { equipment-id: equipment-id })
        (ok true))
      ERR_EQUIPMENT_NOT_FOUND)))

(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? equipment-registry { equipment-id: equipment-id }))

(define-read-only (get-rental-record (equipment-id uint) (renter-id principal))
  (map-get? rental-records { equipment-id: equipment-id, renter-id: renter-id }))


(define-map resource-pools
  { pool-id: uint }
  {
    creator-id: principal,
    pool-name: (string-ascii 50),
    total-funds: uint,
    member-count: uint,
    created-block: uint,
    active: bool
  }
)

(define-map pool-members
  { pool-id: uint, member-id: principal }
  {
    contribution: uint,
    voting-power: uint,
    joined-block: uint
  }
)

(define-map pool-proposals
  { pool-id: uint, proposal-id: uint }
  {
    recipient: principal,
    amount: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    deadline-block: uint
  }
)

(define-data-var next-pool-id uint u1)

(define-public (create-pool (pool-name (string-ascii 50)) (initial-contribution uint))
  (let ((creator-id tx-sender)
        (pool-id (var-get next-pool-id)))
    (asserts! (is-farmer-verified creator-id) ERR_FARMER_NOT_FOUND)
    (asserts! (>= initial-contribution MIN_POOL_CONTRIBUTION) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? initial-contribution creator-id (as-contract tx-sender)))
    (map-set resource-pools
      { pool-id: pool-id }
      {
        creator-id: creator-id,
        pool-name: pool-name,
        total-funds: initial-contribution,
        member-count: u1,
        created-block: stacks-block-height,
        active: true
      })
    (map-set pool-members
      { pool-id: pool-id, member-id: creator-id }
      {
        contribution: initial-contribution,
        voting-power: initial-contribution,
        joined-block: stacks-block-height
      })
    (var-set next-pool-id (+ pool-id u1))
    (ok pool-id)))

(define-public (join-pool (pool-id uint) (contribution uint))
  (let ((member-id tx-sender))
    (asserts! (is-farmer-verified member-id) ERR_FARMER_NOT_FOUND)
    (asserts! (>= contribution MIN_POOL_CONTRIBUTION) ERR_INVALID_AMOUNT)
    (match (map-get? resource-pools { pool-id: pool-id })
      pool-data
      (begin
        (asserts! (get active pool-data) ERR_POOL_NOT_FOUND)
        (asserts! (is-none (map-get? pool-members { pool-id: pool-id, member-id: member-id })) 
                  ERR_ALREADY_POOL_MEMBER)
        (try! (stx-transfer? contribution member-id (as-contract tx-sender)))
        (map-set pool-members
          { pool-id: pool-id, member-id: member-id }
          {
            contribution: contribution,
            voting-power: contribution,
            joined-block: stacks-block-height
          })
        (map-set resource-pools
          { pool-id: pool-id }
          (merge pool-data {
            total-funds: (+ (get total-funds pool-data) contribution),
            member-count: (+ (get member-count pool-data) u1)
          }))
        (ok true))
      ERR_POOL_NOT_FOUND)))

(define-read-only (get-pool-info (pool-id uint))
  (map-get? resource-pools { pool-id: pool-id }))

(define-read-only (get-pool-member (pool-id uint) (member-id principal))
  (map-get? pool-members { pool-id: pool-id, member-id: member-id }))