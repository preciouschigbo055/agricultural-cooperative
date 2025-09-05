;; Agricultural Cooperative Financial Controller Contract
;; This contract manages financial aspects including contributions, profit sharing, and expense management

;; =============================================================================
;; Constants
;; =============================================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED u3001)
(define-constant ERR-MEMBER-NOT-FOUND u3002)
(define-constant ERR-INSUFFICIENT-BALANCE u3003)
(define-constant ERR-TRANSACTION-NOT-FOUND u3004)
(define-constant ERR-EXPENSE-NOT-FOUND u3005)
(define-constant ERR-INVALID-AMOUNT u3006)
(define-constant ERR-BUDGET-EXCEEDED u3007)
(define-constant ERR-DISTRIBUTION-ALREADY-CLAIMED u3008)
(define-constant ERR-DISTRIBUTION-NOT-READY u3009)
(define-constant ERR-INVALID-PERIOD u3010)

(define-constant PROFIT-SHARING-PERCENTAGE u80) ;; 80% of profits shared with members
(define-constant OPERATIONAL-RESERVE-PERCENTAGE u15) ;; 15% for operational reserves
(define-constant DEVELOPMENT-FUND-PERCENTAGE u5) ;; 5% for development fund
(define-constant MINIMUM-CONTRIBUTION u100000) ;; 100 STX minimum contribution in microSTX

;; =============================================================================
;; Data Variables
;; =============================================================================

(define-data-var next-transaction-id uint u1)
(define-data-var next-expense-id uint u1)
(define-data-var next-budget-id uint u1)
(define-data-var total-treasury uint u0)
(define-data-var total-contributions uint u0)
(define-data-var total-expenses uint u0)
(define-data-var operational-reserve uint u0)
(define-data-var development-fund uint u0)
(define-data-var current-profit-period uint u1)

;; =============================================================================
;; Data Maps
;; =============================================================================

;; Member financial records
(define-map member-finances
  { member: principal }
  {
    total-contributions: uint,
    total-profit-received: uint,
    contribution-shares: uint,
    last-contribution-date: uint,
    outstanding-dues: uint,
    credit-score: uint
  }
)

;; Transaction records
(define-map transactions
  { transaction-id: uint }
  {
    member: principal,
    transaction-type: (string-ascii 30),
    amount: uint,
    description: (string-ascii 200),
    date: uint,
    category: (string-ascii 50),
    approved: bool,
    processed: bool
  }
)

;; Expense tracking
(define-map expenses
  { expense-id: uint }
  {
    category: (string-ascii 50),
    description: (string-ascii 200),
    amount: uint,
    payee: (string-ascii 100),
    date: uint,
    approved-by: principal,
    budget-category: (string-ascii 50),
    recurring: bool,
    priority: (string-ascii 20)
  }
)

;; Budget management
(define-map budgets
  { budget-id: uint, category: (string-ascii 50) }
  {
    allocated-amount: uint,
    spent-amount: uint,
    period-start: uint,
    period-end: uint,
    responsible-member: principal,
    status: (string-ascii 20)
  }
)

;; Profit distribution records
(define-map profit-distributions
  { period: uint }
  {
    total-profit: uint,
    distribution-amount: uint,
    reserve-amount: uint,
    development-amount: uint,
    distribution-date: uint,
    total-members: uint,
    distributed: bool
  }
)

;; Individual profit claims
(define-map member-profit-claims
  { member: principal, period: uint }
  {
    entitled-amount: uint,
    claimed: bool,
    claim-date: (optional uint),
    shares-at-distribution: uint
  }
)

;; Financial reporting periods
(define-map financial-reports
  { period: uint }
  {
    start-date: uint,
    end-date: uint,
    total-revenue: uint,
    total-expenses: uint,
    net-profit: uint,
    member-contributions: uint,
    operational-costs: uint,
    equipment-costs: uint,
    maintenance-costs: uint
  }
)

;; Emergency fund management
(define-map emergency-fund
  { fund-type: (string-ascii 30) }
  {
    balance: uint,
    minimum-threshold: uint,
    maximum-threshold: uint,
    last-used: uint,
    usage-count: uint
  }
)

;; =============================================================================
;; Read-only Functions
;; =============================================================================

(define-read-only (get-member-finances (member principal))
  (default-to
    { total-contributions: u0, total-profit-received: u0, contribution-shares: u0, last-contribution-date: u0, outstanding-dues: u0, credit-score: u100 }
    (map-get? member-finances { member: member })
  )
)

(define-read-only (get-transaction-info (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id })
)

(define-read-only (get-expense-info (expense-id uint))
  (map-get? expenses { expense-id: expense-id })
)

(define-read-only (get-budget-info (budget-id uint) (category (string-ascii 50)))
  (map-get? budgets { budget-id: budget-id, category: category })
)

(define-read-only (get-profit-distribution (period uint))
  (map-get? profit-distributions { period: period })
)

(define-read-only (get-member-profit-claim (member principal) (period uint))
  (map-get? member-profit-claims { member: member, period: period })
)

(define-read-only (get-financial-report (period uint))
  (map-get? financial-reports { period: period })
)

(define-read-only (get-treasury-balance)
  {
    total-treasury: (var-get total-treasury),
    operational-reserve: (var-get operational-reserve),
    development-fund: (var-get development-fund),
    available-balance: (- (var-get total-treasury) (+ (var-get operational-reserve) (var-get development-fund)))
  }
)

(define-read-only (calculate-member-profit-share (member principal) (total-profit uint))
  (let
    (
      (member-data (get-member-finances member))
      (total-contribution-shares (var-get total-contributions))
      (member-shares (get contribution-shares member-data))
    )
    (if (> total-contribution-shares u0)
      (/ (* total-profit member-shares) total-contribution-shares)
      u0
    )
  )
)

(define-read-only (get-budget-utilization (category (string-ascii 50)))
  (let
    (
      (current-period (var-get current-profit-period))
    )
    (match (map-get? budgets { budget-id: current-period, category: category })
      budget-data
        {
          allocated: (get allocated-amount budget-data),
          spent: (get spent-amount budget-data),
          remaining: (- (get allocated-amount budget-data) (get spent-amount budget-data)),
          utilization-percentage: (/ (* (get spent-amount budget-data) u100) (get allocated-amount budget-data))
        }
      {
        allocated: u0,
        spent: u0,
        remaining: u0,
        utilization-percentage: u0
      }
    )
  )
)

(define-read-only (get-system-financial-stats)
  {
    total-treasury: (var-get total-treasury),
    total-contributions: (var-get total-contributions),
    total-expenses: (var-get total-expenses),
    operational-reserve: (var-get operational-reserve),
    development-fund: (var-get development-fund),
    next-transaction-id: (var-get next-transaction-id),
    next-expense-id: (var-get next-expense-id),
    current-period: (var-get current-profit-period)
  }
)

;; =============================================================================
;; Public Functions
;; =============================================================================

;; Make contribution to cooperative
(define-public (make-contribution (amount uint) (contribution-type (string-ascii 30)))
  (let
    (
      (current-transaction-id (var-get next-transaction-id))
      (member-data (get-member-finances tx-sender))
    )
    (asserts! (>= amount MINIMUM-CONTRIBUTION) (err ERR-INVALID-AMOUNT))
    (asserts! (>= (stx-get-balance tx-sender) amount) (err ERR-INSUFFICIENT-BALANCE))
    
    ;; Transfer contribution to treasury
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Record transaction
    (map-set transactions
      { transaction-id: current-transaction-id }
      {
        member: tx-sender,
        transaction-type: contribution-type,
        amount: amount,
        description: "Member contribution to cooperative",
        date: block-height,
        category: "contribution",
        approved: true,
        processed: true
      }
    )
    
    ;; Update member finances
    (map-set member-finances
      { member: tx-sender }
      {
        total-contributions: (+ (get total-contributions member-data) amount),
        total-profit-received: (get total-profit-received member-data),
        contribution-shares: (+ (get contribution-shares member-data) amount),
        last-contribution-date: block-height,
        outstanding-dues: (get outstanding-dues member-data),
        credit-score: (+ (get credit-score member-data) u5)
      }
    )
    
    ;; Update system totals
    (var-set next-transaction-id (+ current-transaction-id u1))
    (var-set total-treasury (+ (var-get total-treasury) amount))
    (var-set total-contributions (+ (var-get total-contributions) amount))
    
    (ok current-transaction-id)
  )
)

;; Record expense (treasurer function)
(define-public (record-expense
  (category (string-ascii 50))
  (description (string-ascii 200))
  (amount uint)
  (payee (string-ascii 100))
  (budget-category (string-ascii 50))
  (priority (string-ascii 20))
)
  (let
    (
      (current-expense-id (var-get next-expense-id))
      (current-period (var-get current-profit-period))
    )
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (<= amount (var-get total-treasury)) (err ERR-INSUFFICIENT-BALANCE))
    
    ;; Record expense
    (map-set expenses
      { expense-id: current-expense-id }
      {
        category: category,
        description: description,
        amount: amount,
        payee: payee,
        date: block-height,
        approved-by: tx-sender,
        budget-category: budget-category,
        recurring: false,
        priority: priority
      }
    )
    
    ;; Update system totals
    (var-set next-expense-id (+ current-expense-id u1))
    (var-set total-expenses (+ (var-get total-expenses) amount))
    (var-set total-treasury (- (var-get total-treasury) amount))
    
    (ok current-expense-id)
  )
)

;; Create budget for category
(define-public (create-budget
  (category (string-ascii 50))
  (allocated-amount uint)
  (period-duration uint)
)
  (let
    (
      (current-period (var-get current-profit-period))
      (period-end (+ block-height period-duration))
    )
    (asserts! (> allocated-amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (> period-duration u0) (err ERR-INVALID-PERIOD))
    
    (map-set budgets
      { budget-id: current-period, category: category }
      {
        allocated-amount: allocated-amount,
        spent-amount: u0,
        period-start: block-height,
        period-end: period-end,
        responsible-member: tx-sender,
        status: "active"
      }
    )
    
    (ok true)
  )
)

;; Calculate and initiate profit distribution
(define-public (initiate-profit-distribution (total-revenue uint) (total-operating-costs uint))
  (let
    (
      (current-period (var-get current-profit-period))
      (net-profit (- total-revenue total-operating-costs))
      (distribution-amount (/ (* net-profit PROFIT-SHARING-PERCENTAGE) u100))
      (reserve-amount (/ (* net-profit OPERATIONAL-RESERVE-PERCENTAGE) u100))
      (development-amount (/ (* net-profit DEVELOPMENT-FUND-PERCENTAGE) u100))
    )
    (asserts! (> net-profit u0) (err ERR-INVALID-AMOUNT))
    
    ;; Record profit distribution
    (map-set profit-distributions
      { period: current-period }
      {
        total-profit: net-profit,
        distribution-amount: distribution-amount,
        reserve-amount: reserve-amount,
        development-amount: development-amount,
        distribution-date: block-height,
        total-members: u0,
        distributed: false
      }
    )
    
    ;; Update reserves and funds
    (var-set operational-reserve (+ (var-get operational-reserve) reserve-amount))
    (var-set development-fund (+ (var-get development-fund) development-amount))
    
    ;; Record financial report
    (map-set financial-reports
      { period: current-period }
      {
        start-date: (- block-height u1008),
        end-date: block-height,
        total-revenue: total-revenue,
        total-expenses: total-operating-costs,
        net-profit: net-profit,
        member-contributions: (var-get total-contributions),
        operational-costs: total-operating-costs,
        equipment-costs: u0,
        maintenance-costs: u0
      }
    )
    
    ;; Move to next period
    (var-set current-profit-period (+ current-period u1))
    
    (ok current-period)
  )
)

;; Claim profit distribution
(define-public (claim-profit-distribution (period uint))
  (let
    (
      (distribution-data (unwrap! (map-get? profit-distributions { period: period }) (err ERR-DISTRIBUTION-NOT-READY)))
      (existing-claim (map-get? member-profit-claims { member: tx-sender, period: period }))
      (member-data (get-member-finances tx-sender))
      (entitled-amount (calculate-member-profit-share tx-sender (get distribution-amount distribution-data)))
    )
    (asserts! (is-none existing-claim) (err ERR-DISTRIBUTION-ALREADY-CLAIMED))
    (asserts! (> entitled-amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (>= (var-get total-treasury) entitled-amount) (err ERR-INSUFFICIENT-BALANCE))
    
    ;; Record claim
    (map-set member-profit-claims
      { member: tx-sender, period: period }
      {
        entitled-amount: entitled-amount,
        claimed: true,
        claim-date: (some block-height),
        shares-at-distribution: (get contribution-shares member-data)
      }
    )
    
    ;; Transfer profit share
    (try! (as-contract (stx-transfer? entitled-amount tx-sender tx-sender)))
    
    ;; Update member finances
    (map-set member-finances
      { member: tx-sender }
      (merge member-data {
        total-profit-received: (+ (get total-profit-received member-data) entitled-amount)
      })
    )
    
    ;; Update treasury
    (var-set total-treasury (- (var-get total-treasury) entitled-amount))
    
    (ok entitled-amount)
  )
)

;; Deposit to emergency fund
(define-public (deposit-emergency-fund (fund-type (string-ascii 30)) (amount uint))
  (let
    (
      (fund-data (default-to
        { balance: u0, minimum-threshold: u0, maximum-threshold: u1000000, last-used: u0, usage-count: u0 }
        (map-get? emergency-fund { fund-type: fund-type })
      ))
    )
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (>= (stx-get-balance tx-sender) amount) (err ERR-INSUFFICIENT-BALANCE))
    
    ;; Transfer to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update emergency fund
    (map-set emergency-fund
      { fund-type: fund-type }
      (merge fund-data {
        balance: (+ (get balance fund-data) amount)
      })
    )
    
    (ok true)
  )
)
