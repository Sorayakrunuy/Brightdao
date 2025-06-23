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

(define-constant STATUS_REPORTED u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_IN_PROGRESS u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_REJECTED u4)

(define-constant VOTING_PERIOD u144)
(define-constant MIN_VOTES_REQUIRED u3)

(define-data-var next-report-id uint u1)
(define-data-var treasury-balance uint u0)
(define-data-var total-members uint u0)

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

(define-public (join-dao)
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? dao-members caller)) ERR_NOT_AUTHORIZED)
    (map-set dao-members caller {
      joined-at: stacks-block-height,
      reputation: u0,
      is-contractor: false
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