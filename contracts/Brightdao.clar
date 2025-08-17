;; title: Brightdao
;; version: 1.0.0
;; summary: Streetlight Maintenance DAO for tracking and funding repairs
;; description: A decentralized autonomous organization for managing streetlight maintenance requests and funding

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_REPORT_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_VOTED (err u104))
(define-constant ERR_VOTING_CLOSED (err u105))
(define-constant ERR_INVALID_STATUS (err u106))
(define-constant ERR_NOT_CONTRACTOR (err u107))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u108))
(define-constant ERR_NO_REWARDS_AVAILABLE (err u109))
(define-constant ERR_INVALID_PERIOD (err u110))
(define-constant ERR_REWARD_SYSTEM_INACTIVE (err u111))
(define-constant ERR_EMERGENCY_NOT_FOUND (err u112))
(define-constant ERR_INVALID_SEVERITY (err u113))
(define-constant ERR_EMERGENCY_ALREADY_HANDLED (err u114))
(define-constant ERR_RESPONSE_TIME_EXCEEDED (err u115))
(define-constant ERR_INSUFFICIENT_EMERGENCY_FUNDS (err u116))

(define-constant STATUS_REPORTED u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_IN_PROGRESS u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_REJECTED u4)

(define-constant VOTING_PERIOD u144)
(define-constant MIN_VOTES_REQUIRED u3)
(define-constant REWARD_DISTRIBUTION_PERIOD u1008)
(define-constant MIN_ACTIVITY_THRESHOLD u3)
(define-constant REWARD_POOL_PERCENTAGE u5)
(define-constant MAX_REWARD_MULTIPLIER u300)
(define-constant EMERGENCY_VOTING_PERIOD u24)
(define-constant EMERGENCY_RESPONSE_TIME u48)
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

(define-data-var next-report-id uint u1)
(define-data-var treasury-balance uint u0)
(define-data-var total-members uint u0)
(define-data-var current-reward-period uint u1)
(define-data-var reward-system-active bool true)
(define-data-var last-reward-distribution uint u0)
(define-data-var next-emergency-id uint u1)
(define-data-var emergency-fund-balance uint u0)

(define-map streetlight-reports
  uint
  {
    reporter: principal,
    location: (string-ascii 100),
    description: (string-ascii 500),
    funding-requested: uint,
    votes-for: uint,
    votes-against: uint,
    status: uint,
    contractor: (optional principal),
    created-at: uint,
    voting-ends-at: uint
  }
)

(define-map member-votes
  { report-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map dao-members
  principal
  { joined-at: uint, reputation: uint, is-contractor: bool }
)

(define-map member-contributions
  principal
  uint
)

(define-map contractor-profiles
  principal
  { 
    name: (string-ascii 50),
    specialization: (string-ascii 100),
    completed-jobs: uint,
    rating: uint
  }
)

(define-map member-activity
  principal
  {
    reports-created: uint,
    votes-cast: uint,
    successful-votes: uint,
    last-activity: uint,
    activity-score: uint
  }
)

(define-map reward-claims
  { period: uint, member: principal }
  { amount: uint, claimed-at: uint }
)

(define-map period-statistics
  uint
  {
    total-participants: uint,
    total-reward-pool: uint,
    distribution-complete: bool,
    period-start: uint,
    period-end: uint
  }
)

(define-map emergency-reports
  uint
  {
    reporter: principal,
    location: (string-ascii 100),
    description: (string-ascii 500),
    severity: uint,
    funding-requested: uint,
    votes-for: uint,
    votes-against: uint,
    status: uint,
    contractor: (optional principal),
    created-at: uint,
    voting-ends-at: uint,
    response-deadline: uint,
    escalated: bool
  }
)

(define-map emergency-votes
  { emergency-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map contractor-emergency-response
  principal
  {
    active-emergencies: uint,
    avg-response-time: uint,
    emergency-rating: uint,
    penalties: uint
  }
)

(define-map emergency-escalations
  uint
  {
    escalated-at: uint,
    escalated-by: principal,
    reason: (string-ascii 200),
    resolved: bool
  }
)

(define-public (join-dao)
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (map-set dao-members caller {
      joined-at: stacks-block-height,
      reputation: u0,
      is-contractor: false
    })
    (map-set member-activity caller {
      reports-created: u0,
      votes-cast: u0,
      successful-votes: u0,
      last-activity: stacks-block-height,
      activity-score: u0
    })
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (register-contractor (name (string-ascii 50)) (specialization (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (map-set dao-members caller 
      (merge (unwrap-panic (map-get? dao-members caller)) { is-contractor: true }))
    (map-set contractor-profiles caller {
      name: name,
      specialization: specialization,
      completed-jobs: u0,
      rating: u50
    })
    (ok true)
  )
)

(define-public (contribute-to-treasury (amount uint))
  (let ((caller tx-sender))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount caller (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (map-set member-contributions caller 
      (+ (default-to u0 (map-get? member-contributions caller)) amount))
    (ok true)
  )
)

(define-public (contribute-to-emergency-fund (amount uint))
  (let ((caller tx-sender))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount caller (as-contract tx-sender)))
    (var-set emergency-fund-balance (+ (var-get emergency-fund-balance) amount))
    (ok true)
  )
)

(define-public (report-streetlight-issue 
  (location (string-ascii 100)) 
  (description (string-ascii 500)) 
  (funding-requested uint))
  (let (
    (caller tx-sender)
    (report-id (var-get next-report-id))
    (current-height stacks-block-height)
  )
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (asserts! (> funding-requested u0) ERR_INVALID_AMOUNT)
    (asserts! (<= funding-requested (var-get treasury-balance)) ERR_INSUFFICIENT_FUNDS)
    
    (map-set streetlight-reports report-id {
      reporter: caller,
      location: location,
      description: description,
      funding-requested: funding-requested,
      votes-for: u0,
      votes-against: u0,
      status: STATUS_REPORTED,
      contractor: none,
      created-at: current-height,
      voting-ends-at: (+ current-height VOTING_PERIOD)
    })
    
    (var-set next-report-id (+ report-id u1))
    (ok report-id)
  )
)

(define-public (vote-on-report (report-id uint) (vote-for bool))
  (let (
    (caller tx-sender)
    (report (unwrap! (map-get? streetlight-reports report-id) ERR_REPORT_NOT_FOUND))
    (current-height stacks-block-height)
  )
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? member-votes { report-id: report-id, voter: caller })) ERR_ALREADY_VOTED)
    (asserts! (< current-height (get voting-ends-at report)) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status report) STATUS_REPORTED) ERR_INVALID_STATUS)
    
    (map-set member-votes { report-id: report-id, voter: caller } {
      vote: vote-for,
      voted-at: current-height
    })
    
    (if vote-for
      (map-set streetlight-reports report-id 
        (merge report { votes-for: (+ (get votes-for report) u1) }))
      (map-set streetlight-reports report-id 
        (merge report { votes-against: (+ (get votes-against report) u1) }))
    )
    
    (ok true)
  )
)

(define-public (finalize-voting (report-id uint))
  (let (
    (report (unwrap! (map-get? streetlight-reports report-id) ERR_REPORT_NOT_FOUND))
    (current-height stacks-block-height)
    (total-votes (+ (get votes-for report) (get votes-against report)))
  )
    (asserts! (>= current-height (get voting-ends-at report)) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status report) STATUS_REPORTED) ERR_INVALID_STATUS)
    (asserts! (>= total-votes MIN_VOTES_REQUIRED) ERR_INSUFFICIENT_FUNDS)
    
    (if (> (get votes-for report) (get votes-against report))
      (map-set streetlight-reports report-id 
        (merge report { status: STATUS_APPROVED }))
      (map-set streetlight-reports report-id 
        (merge report { status: STATUS_REJECTED }))
    )
    
    (ok true)
  )
)

(define-public (accept-job (report-id uint))
  (let (
    (caller tx-sender)
    (report (unwrap! (map-get? streetlight-reports report-id) ERR_REPORT_NOT_FOUND))
    (member-info (unwrap! (map-get? dao-members caller) ERR_NOT_AUTHORIZED))
  )
    (asserts! (get is-contractor member-info) ERR_NOT_CONTRACTOR)
    (asserts! (is-eq (get status report) STATUS_APPROVED) ERR_INVALID_STATUS)
    (asserts! (is-none (get contractor report)) ERR_NOT_AUTHORIZED)
    
    (map-set streetlight-reports report-id 
      (merge report { 
        status: STATUS_IN_PROGRESS,
        contractor: (some caller)
      }))
    
    (ok true)
  )
)

(define-public (complete-job (report-id uint))
  (let (
    (caller tx-sender)
    (report (unwrap! (map-get? streetlight-reports report-id) ERR_REPORT_NOT_FOUND))
    (funding-amount (get funding-requested report))
  )
    (asserts! (is-eq (some caller) (get contractor report)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status report) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)
    (asserts! (>= (var-get treasury-balance) funding-amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? funding-amount tx-sender caller)))
    (var-set treasury-balance (- (var-get treasury-balance) funding-amount))
    
    (map-set streetlight-reports report-id 
      (merge report { status: STATUS_COMPLETED }))
    
    (let ((contractor-profile (unwrap-panic (map-get? contractor-profiles caller))))
      (map-set contractor-profiles caller 
        (merge contractor-profile { 
          completed-jobs: (+ (get completed-jobs contractor-profile) u1)
        }))
    )
    
    (ok true)
  )
)

(define-public (report-emergency 
  (location (string-ascii 100)) 
  (description (string-ascii 500)) 
  (severity uint) 
  (funding-requested uint))
  (let (
    (caller tx-sender)
    (emergency-id (var-get next-emergency-id))
    (current-height stacks-block-height)
    (response-deadline (+ current-height EMERGENCY_RESPONSE_TIME))
  )
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (asserts! (> funding-requested u0) ERR_INVALID_AMOUNT)
    (asserts! (<= funding-requested (var-get emergency-fund-balance)) ERR_INSUFFICIENT_EMERGENCY_FUNDS)
    (asserts! (and (>= severity SEVERITY_LOW) (<= severity SEVERITY_CRITICAL)) ERR_INVALID_SEVERITY)
    
    (map-set emergency-reports emergency-id {
      reporter: caller,
      location: location,
      description: description,
      severity: severity,
      funding-requested: funding-requested,
      votes-for: u0,
      votes-against: u0,
      status: STATUS_REPORTED,
      contractor: none,
      created-at: current-height,
      voting-ends-at: (+ current-height EMERGENCY_VOTING_PERIOD),
      response-deadline: response-deadline,
      escalated: false
    })
    
    (var-set next-emergency-id (+ emergency-id u1))
    (ok emergency-id)
  )
)

(define-public (vote-on-emergency (emergency-id uint) (vote-for bool))
  (let (
    (caller tx-sender)
    (emergency (unwrap! (map-get? emergency-reports emergency-id) ERR_EMERGENCY_NOT_FOUND))
    (current-height stacks-block-height)
  )
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? emergency-votes { emergency-id: emergency-id, voter: caller })) ERR_ALREADY_VOTED)
    (asserts! (< current-height (get voting-ends-at emergency)) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status emergency) STATUS_REPORTED) ERR_INVALID_STATUS)
    
    (map-set emergency-votes { emergency-id: emergency-id, voter: caller } {
      vote: vote-for,
      voted-at: current-height
    })
    
    (if vote-for
      (map-set emergency-reports emergency-id 
        (merge emergency { votes-for: (+ (get votes-for emergency) u1) }))
      (map-set emergency-reports emergency-id 
        (merge emergency { votes-against: (+ (get votes-against emergency) u1) }))
    )
    
    (ok true)
  )
)

(define-public (auto-approve-emergency (emergency-id uint))
  (let (
    (emergency (unwrap! (map-get? emergency-reports emergency-id) ERR_EMERGENCY_NOT_FOUND))
    (current-height stacks-block-height)
    (total-votes (+ (get votes-for emergency) (get votes-against emergency)))
    (severity (get severity emergency))
  )
    (asserts! (or 
      (>= current-height (get voting-ends-at emergency))
      (and (>= severity SEVERITY_HIGH) (>= total-votes u2))
      (and (is-eq severity SEVERITY_CRITICAL) (>= total-votes u1))
    ) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status emergency) STATUS_REPORTED) ERR_INVALID_STATUS)
    
    (if (or 
         (> (get votes-for emergency) (get votes-against emergency))
         (and (is-eq severity SEVERITY_CRITICAL) (> (get votes-for emergency) u0))
        )
      (map-set emergency-reports emergency-id 
        (merge emergency { status: STATUS_APPROVED }))
      (map-set emergency-reports emergency-id 
        (merge emergency { status: STATUS_REJECTED }))
    )
    
    (ok true)
  )
)

(define-public (accept-emergency-job (emergency-id uint))
  (let (
    (caller tx-sender)
    (emergency (unwrap! (map-get? emergency-reports emergency-id) ERR_EMERGENCY_NOT_FOUND))
    (member-info (unwrap! (map-get? dao-members caller) ERR_NOT_AUTHORIZED))
    (current-height stacks-block-height)
  )
    (asserts! (get is-contractor member-info) ERR_NOT_CONTRACTOR)
    (asserts! (is-eq (get status emergency) STATUS_APPROVED) ERR_INVALID_STATUS)
    (asserts! (is-none (get contractor emergency)) ERR_NOT_AUTHORIZED)
    (asserts! (< current-height (get response-deadline emergency)) ERR_RESPONSE_TIME_EXCEEDED)
    
    (map-set emergency-reports emergency-id 
      (merge emergency { 
        status: STATUS_IN_PROGRESS,
        contractor: (some caller)
      }))
    
    (let ((contractor-stats (default-to { active-emergencies: u0, avg-response-time: u0, emergency-rating: u50, penalties: u0 } 
                              (map-get? contractor-emergency-response caller))))
      (map-set contractor-emergency-response caller 
        (merge contractor-stats { 
          active-emergencies: (+ (get active-emergencies contractor-stats) u1)
        }))
    )
    
    (ok true)
  )
)

(define-public (complete-emergency-job (emergency-id uint))
  (let (
    (caller tx-sender)
    (emergency (unwrap! (map-get? emergency-reports emergency-id) ERR_EMERGENCY_NOT_FOUND))
    (funding-amount (get funding-requested emergency))
    (current-height stacks-block-height)
    (response-time (- current-height (get created-at emergency)))
  )
    (asserts! (is-eq (some caller) (get contractor emergency)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status emergency) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)
    (asserts! (>= (var-get emergency-fund-balance) funding-amount) ERR_INSUFFICIENT_EMERGENCY_FUNDS)
    
    (try! (as-contract (stx-transfer? funding-amount tx-sender caller)))
    (var-set emergency-fund-balance (- (var-get emergency-fund-balance) funding-amount))
    
    (map-set emergency-reports emergency-id 
      (merge emergency { status: STATUS_COMPLETED }))
    
    (let ((contractor-stats (unwrap-panic (map-get? contractor-emergency-response caller))))
      (map-set contractor-emergency-response caller 
        (merge contractor-stats { 
          active-emergencies: (- (get active-emergencies contractor-stats) u1),
          avg-response-time: (/ (+ (* (get avg-response-time contractor-stats) u9) response-time) u10)
        }))
    )
    
    (ok true)
  )
)

(define-public (escalate-emergency (emergency-id uint) (reason (string-ascii 200)))
  (let (
    (caller tx-sender)
    (emergency (unwrap! (map-get? emergency-reports emergency-id) ERR_EMERGENCY_NOT_FOUND))
    (current-height stacks-block-height)
  )
    (asserts! (is-some (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (asserts! (>= current-height (get response-deadline emergency)) ERR_RESPONSE_TIME_EXCEEDED)
    (asserts! (not (get escalated emergency)) ERR_EMERGENCY_ALREADY_HANDLED)
    
    (map-set emergency-reports emergency-id 
      (merge emergency { escalated: true }))
    
    (map-set emergency-escalations emergency-id {
      escalated-at: current-height,
      escalated-by: caller,
      reason: reason,
      resolved: false
    })
    
    (ok true)
  )
)

(define-private (update-member-activity (member principal) (action (string-ascii 10)))
  (let ((activity (default-to { reports-created: u0, votes-cast: u0, successful-votes: u0, last-activity: u0, activity-score: u0 } 
                    (map-get? member-activity member))))
    (if (is-eq action "report")
      (begin
        (map-set member-activity member 
          (merge activity { 
            reports-created: (+ (get reports-created activity) u1),
            last-activity: stacks-block-height,
            activity-score: (+ (get activity-score activity) u10)
          }))
        (ok true)
      )
      (if (is-eq action "vote")
        (begin
          (map-set member-activity member 
            (merge activity { 
              votes-cast: (+ (get votes-cast activity) u1),
              last-activity: stacks-block-height,
              activity-score: (+ (get activity-score activity) u5)
            }))
          (ok true)
        )
        (ok true)
      )
    )
  )
)

(define-private (calculate-member-reward (member principal) (period uint))
  (let (
    (activity (default-to { reports-created: u0, votes-cast: u0, successful-votes: u0, last-activity: u0, activity-score: u0 } 
                (map-get? member-activity member)))
    (member-info (unwrap! (map-get? dao-members member) u0))
    (base-score (get activity-score activity))
    (reputation-multiplier (if (< (+ (get reputation member-info) u100) MAX_REWARD_MULTIPLIER) 
                            (+ (get reputation member-info) u100) 
                            MAX_REWARD_MULTIPLIER))
    (activity-multiplier (if (>= (get votes-cast activity) MIN_ACTIVITY_THRESHOLD) u150 u100))
  )
    (/ (* base-score reputation-multiplier activity-multiplier) u10000)
  )
)

(define-public (initialize-reward-period)
  (let (
    (current-height stacks-block-height)
    (last-distribution (var-get last-reward-distribution))
    (period (var-get current-reward-period))
  )
    (asserts! (var-get reward-system-active) ERR_REWARD_SYSTEM_INACTIVE)
    (asserts! (>= (- current-height last-distribution) REWARD_DISTRIBUTION_PERIOD) ERR_INVALID_PERIOD)
    
    (let ((reward-pool (/ (* (var-get treasury-balance) REWARD_POOL_PERCENTAGE) u100)))
      (map-set period-statistics period {
        total-participants: u0,
        total-reward-pool: reward-pool,
        distribution-complete: false,
        period-start: current-height,
        period-end: (+ current-height REWARD_DISTRIBUTION_PERIOD)
      })
      (var-set last-reward-distribution current-height)
      (var-set current-reward-period (+ period u1))
      (ok period)
    )
  )
)

(define-public (calculate-and-distribute-rewards (member principal))
  (let (
    (current-period (- (var-get current-reward-period) u1))
    (period-stats (unwrap! (map-get? period-statistics current-period) ERR_INVALID_PERIOD))
    (member-reward (calculate-member-reward member current-period))
  )
    (asserts! (var-get reward-system-active) ERR_REWARD_SYSTEM_INACTIVE)
    (asserts! (is-none (map-get? reward-claims { period: current-period, member: member })) ERR_REWARD_ALREADY_CLAIMED)
    (asserts! (> member-reward u0) ERR_NO_REWARDS_AVAILABLE)
    (asserts! (>= (get total-reward-pool period-stats) member-reward) ERR_INSUFFICIENT_FUNDS)
    
    (map-set reward-claims { period: current-period, member: member } {
      amount: member-reward,
      claimed-at: stacks-block-height
    })
    
    (map-set period-statistics current-period 
      (merge period-stats { 
        total-participants: (+ (get total-participants period-stats) u1),
        total-reward-pool: (- (get total-reward-pool period-stats) member-reward)
      }))
    
    (ok member-reward)
  )
)

(define-public (claim-reward (period uint))
  (let (
    (caller tx-sender)
    (reward-data (unwrap! (map-get? reward-claims { period: period, member: caller }) ERR_NO_REWARDS_AVAILABLE))
    (reward-amount (get amount reward-data))
  )
    (asserts! (var-get reward-system-active) ERR_REWARD_SYSTEM_INACTIVE)
    (asserts! (>= (var-get treasury-balance) reward-amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender caller)))
    (var-set treasury-balance (- (var-get treasury-balance) reward-amount))
    
    (map-delete reward-claims { period: period, member: caller })
    
    (ok reward-amount)
  )
)

(define-public (update-successful-votes (report-id uint))
  (let (
    (report (unwrap! (map-get? streetlight-reports report-id) ERR_REPORT_NOT_FOUND))
    (winning-vote (> (get votes-for report) (get votes-against report)))
  )
    (asserts! (is-eq (get status report) STATUS_APPROVED) ERR_INVALID_STATUS)
    
    (fold update-voter-success 
      (list { report-id: report-id, winning-vote: winning-vote })
      (ok true))
  )
)

(define-private (update-voter-success (vote-data { report-id: uint, winning-vote: bool }) (acc (response bool uint)))
  (let (
    (report-id (get report-id vote-data))
    (winning-vote (get winning-vote vote-data))
  )
    (match acc
      success (ok true)
      error (err error)
    )
  )
)

(define-public (toggle-reward-system (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set reward-system-active active)
    (ok active)
  )
)

(define-read-only (get-report (report-id uint))
  (map-get? streetlight-reports report-id)
)

(define-read-only (get-member-info (member principal))
  (map-get? dao-members member)
)

(define-read-only (get-contractor-profile (contractor principal))
  (map-get? contractor-profiles contractor)
)

(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

(define-read-only (get-total-members)
  (var-get total-members)
)

(define-read-only (get-member-vote (report-id uint) (voter principal))
  (map-get? member-votes { report-id: report-id, voter: voter })
)

(define-read-only (get-member-contributions (member principal))
  (default-to u0 (map-get? member-contributions member))
)

(define-read-only (get-next-report-id)
  (var-get next-report-id)
)

(define-read-only (can-vote (report-id uint))
  (match (map-get? streetlight-reports report-id)
    report (and 
      (< stacks-block-height (get voting-ends-at report))
      (is-eq (get status report) STATUS_REPORTED))
    false
  )
)

(define-read-only (get-member-activity (member principal))
  (map-get? member-activity member)
)

(define-read-only (get-reward-claim (period uint) (member principal))
  (map-get? reward-claims { period: period, member: member })
)

(define-read-only (get-period-statistics (period uint))
  (map-get? period-statistics period)
)

(define-read-only (get-current-reward-period)
  (var-get current-reward-period)
)

(define-read-only (get-reward-system-status)
  (var-get reward-system-active)
)

(define-read-only (calculate-potential-reward (member principal))
  (let (
    (current-period (- (var-get current-reward-period) u1))
    (calculated-reward (calculate-member-reward member current-period))
  )
    (some calculated-reward)
  )
)

(define-read-only (get-last-reward-distribution)
  (var-get last-reward-distribution)
)

(define-read-only (get-reward-pool-info)
  (let (
    (current-period (- (var-get current-reward-period) u1))
    (period-stats (map-get? period-statistics current-period))
    (total-treasury (var-get treasury-balance))
    (available-pool (/ (* total-treasury REWARD_POOL_PERCENTAGE) u100))
  )
    {
      total-treasury: total-treasury,
      available-pool: available-pool,
      current-period: current-period,
      period-stats: period-stats
    }
  )
)

(define-read-only (get-voting-status (report-id uint))
  (match (map-get? streetlight-reports report-id)
    report (some {
      votes-for: (get votes-for report),
      votes-against: (get votes-against report),
      voting-ends-at: (get voting-ends-at report),
      can-vote: (can-vote report-id)
    })
    none
  )
)

(define-read-only (get-emergency-report (emergency-id uint))
  (map-get? emergency-reports emergency-id)
)

(define-read-only (get-emergency-vote (emergency-id uint) (voter principal))
  (map-get? emergency-votes { emergency-id: emergency-id, voter: voter })
)

(define-read-only (get-contractor-emergency-stats (contractor principal))
  (map-get? contractor-emergency-response contractor)
)

(define-read-only (get-emergency-escalation (emergency-id uint))
  (map-get? emergency-escalations emergency-id)
)

(define-read-only (get-emergency-fund-balance)
  (var-get emergency-fund-balance)
)

(define-read-only (get-next-emergency-id)
  (var-get next-emergency-id)
)

(define-read-only (can-vote-emergency (emergency-id uint))
  (match (map-get? emergency-reports emergency-id)
    emergency (and 
      (< stacks-block-height (get voting-ends-at emergency))
      (is-eq (get status emergency) STATUS_REPORTED))
    false
  )
)

(define-read-only (is-emergency-escalated (emergency-id uint))
  (match (map-get? emergency-reports emergency-id)
    emergency (get escalated emergency)
    false
  )
)

(define-read-only (get-emergency-severity-info (emergency-id uint))
  (match (map-get? emergency-reports emergency-id)
    emergency (some {
      severity: (get severity emergency),
      response-deadline: (get response-deadline emergency),
      voting-ends-at: (get voting-ends-at emergency),
      is-critical: (is-eq (get severity emergency) SEVERITY_CRITICAL)
    })
    none
  )
)



