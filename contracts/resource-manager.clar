;; Agricultural Cooperative Resource Manager Contract
;; This contract manages shared resources, equipment booking, and resource optimization

;; =============================================================================
;; Constants
;; =============================================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED u2001)
(define-constant ERR-RESOURCE-NOT-FOUND u2002)
(define-constant ERR-RESOURCE-ALREADY-EXISTS u2003)
(define-constant ERR-BOOKING-NOT-FOUND u2004)
(define-constant ERR-RESOURCE-NOT-AVAILABLE u2005)
(define-constant ERR-BOOKING-CONFLICT u2006)
(define-constant ERR-INSUFFICIENT-BALANCE u2007)
(define-constant ERR-INVALID-DURATION u2008)
(define-constant ERR-PAST-DATE u2009)
(define-constant ERR-MEMBER-NOT-FOUND u2010)

(define-constant BLOCKS-PER-DAY u144)
(define-constant MAX-BOOKING-DURATION u1008) ;; ~1 week in blocks
(define-constant MIN-BOOKING-DURATION u24) ;; ~4 hours in blocks

;; =============================================================================
;; Data Variables
;; =============================================================================

(define-data-var next-resource-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var total-resources uint u0)
(define-data-var total-bookings uint u0)
(define-data-var resource-pool-balance uint u0)

;; =============================================================================
;; Data Maps
;; =============================================================================

;; Resource information
(define-map resources
  { resource-id: uint }
  {
    name: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 300),
    owner: principal,
    cost-per-hour: uint,
    deposit-required: uint,
    location: (string-ascii 200),
    maintenance-cost: uint,
    available: bool,
    condition: (string-ascii 20),
    last-maintenance: uint,
    total-usage-hours: uint
  }
)

;; Resource booking records
(define-map bookings
  { booking-id: uint }
  {
    resource-id: uint,
    member: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    deposit-paid: uint,
    status: (string-ascii 20),
    booking-date: uint,
    actual-start: (optional uint),
    actual-end: (optional uint),
    damage-reported: bool
  }
)

;; Member resource usage statistics
(define-map member-usage-stats
  { member: principal }
  {
    total-bookings: uint,
    total-hours-used: uint,
    total-spent: uint,
    reliability-score: uint,
    damage-incidents: uint,
    late-returns: uint
  }
)

;; Resource utilization tracking
(define-map resource-utilization
  { resource-id: uint, month: uint }
  {
    hours-booked: uint,
    revenue-generated: uint,
    maintenance-performed: uint,
    damage-incidents: uint
  }
)

;; Bulk purchase coordination
(define-map bulk-purchases
  { purchase-id: uint }
  {
    item-name: (string-ascii 100),
    description: (string-ascii 300),
    unit-price: uint,
    min-quantity: uint,
    current-commitments: uint,
    deadline: uint,
    coordinator: principal,
    status: (string-ascii 20),
    total-cost: uint
  }
)

;; Member commitments to bulk purchases
(define-map purchase-commitments
  { purchase-id: uint, member: principal }
  {
    quantity: uint,
    committed-amount: uint,
    paid: bool
  }
)

;; Seasonal resource planning
(define-map seasonal-plans
  { season: (string-ascii 20), resource-category: (string-ascii 50) }
  {
    expected-demand: uint,
    recommended-inventory: uint,
    estimated-cost: uint,
    priority-level: uint
  }
)

;; =============================================================================
;; Read-only Functions
;; =============================================================================

(define-read-only (get-resource-info (resource-id uint))
  (map-get? resources { resource-id: resource-id })
)

(define-read-only (get-booking-info (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-member-usage-stats (member principal))
  (default-to
    { total-bookings: u0, total-hours-used: u0, total-spent: u0, reliability-score: u100, damage-incidents: u0, late-returns: u0 }
    (map-get? member-usage-stats { member: member })
  )
)

(define-read-only (get-resource-utilization (resource-id uint) (month uint))
  (default-to
    { hours-booked: u0, revenue-generated: u0, maintenance-performed: u0, damage-incidents: u0 }
    (map-get? resource-utilization { resource-id: resource-id, month: month })
  )
)

(define-read-only (get-resource-availability (resource-id uint) (start-block uint) (end-block uint))
  (let
    (
      (resource-data (unwrap! (map-get? resources { resource-id: resource-id }) (err ERR-RESOURCE-NOT-FOUND)))
    )
    (ok (and 
      (get available resource-data)
      (is-resource-free resource-id start-block end-block)
    ))
  )
)

(define-read-only (is-resource-free (resource-id uint) (start-block uint) (end-block uint))
  ;; This is a simplified check - in production, you'd iterate through all bookings
  ;; to check for conflicts within the specified time range
  true
)

(define-read-only (calculate-booking-cost (resource-id uint) (duration-blocks uint))
  (match (map-get? resources { resource-id: resource-id })
    resource-data 
      (let 
        (
          (hours (/ duration-blocks u6)) ;; approximate blocks to hours
          (total-cost (* hours (get cost-per-hour resource-data)))
        )
        (ok { 
          total-cost: total-cost, 
          deposit: (get deposit-required resource-data),
          hourly-rate: (get cost-per-hour resource-data),
          duration-hours: hours
        })
      )
    (err ERR-RESOURCE-NOT-FOUND)
  )
)

(define-read-only (get-seasonal-plan (season (string-ascii 20)) (category (string-ascii 50)))
  (map-get? seasonal-plans { season: season, resource-category: category })
)

(define-read-only (get-bulk-purchase-info (purchase-id uint))
  (map-get? bulk-purchases { purchase-id: purchase-id })
)

(define-read-only (get-purchase-commitment (purchase-id uint) (member principal))
  (map-get? purchase-commitments { purchase-id: purchase-id, member: member })
)

(define-read-only (get-system-stats)
  {
    total-resources: (var-get total-resources),
    total-bookings: (var-get total-bookings),
    resource-pool-balance: (var-get resource-pool-balance),
    next-resource-id: (var-get next-resource-id),
    next-booking-id: (var-get next-booking-id)
  }
)

;; =============================================================================
;; Public Functions
;; =============================================================================

;; Add new resource to the cooperative
(define-public (add-resource 
  (name (string-ascii 100))
  (category (string-ascii 50))
  (description (string-ascii 300))
  (cost-per-hour uint)
  (deposit-required uint)
  (location (string-ascii 200))
  (maintenance-cost uint)
)
  (let
    (
      (current-resource-id (var-get next-resource-id))
    )
    ;; Store resource information
    (map-set resources
      { resource-id: current-resource-id }
      {
        name: name,
        category: category,
        description: description,
        owner: tx-sender,
        cost-per-hour: cost-per-hour,
        deposit-required: deposit-required,
        location: location,
        maintenance-cost: maintenance-cost,
        available: true,
        condition: "good",
        last-maintenance: block-height,
        total-usage-hours: u0
      }
    )
    
    ;; Update counters
    (var-set next-resource-id (+ current-resource-id u1))
    (var-set total-resources (+ (var-get total-resources) u1))
    
    (ok current-resource-id)
  )
)

;; Book a resource for specific time period
(define-public (book-resource 
  (resource-id uint)
  (start-block uint)
  (duration-blocks uint)
)
  (let
    (
      (current-booking-id (var-get next-booking-id))
      (resource-data (unwrap! (map-get? resources { resource-id: resource-id }) (err ERR-RESOURCE-NOT-FOUND)))
      (end-block (+ start-block duration-blocks))
      (cost-calculation (unwrap! (calculate-booking-cost resource-id duration-blocks) (err ERR-RESOURCE-NOT-FOUND)))
      (total-cost (get total-cost cost-calculation))
      (deposit (get deposit-required resource-data))
    )
    (asserts! (get available resource-data) (err ERR-RESOURCE-NOT-AVAILABLE))
    (asserts! (>= start-block block-height) (err ERR-PAST-DATE))
    (asserts! (and (>= duration-blocks MIN-BOOKING-DURATION) (<= duration-blocks MAX-BOOKING-DURATION)) (err ERR-INVALID-DURATION))
    (asserts! (>= (stx-get-balance tx-sender) (+ total-cost deposit)) (err ERR-INSUFFICIENT-BALANCE))
    (asserts! (is-resource-free resource-id start-block end-block) (err ERR-BOOKING-CONFLICT))
    
    ;; Transfer payment and deposit
    (try! (stx-transfer? (+ total-cost deposit) tx-sender (as-contract tx-sender)))
    
    ;; Create booking record
    (map-set bookings
      { booking-id: current-booking-id }
      {
        resource-id: resource-id,
        member: tx-sender,
        start-block: start-block,
        end-block: end-block,
        total-cost: total-cost,
        deposit-paid: deposit,
        status: "confirmed",
        booking-date: block-height,
        actual-start: none,
        actual-end: none,
        damage-reported: false
      }
    )
    
    ;; Update resource pool balance
    (var-set resource-pool-balance (+ (var-get resource-pool-balance) total-cost))
    
    ;; Update counters
    (var-set next-booking-id (+ current-booking-id u1))
    (var-set total-bookings (+ (var-get total-bookings) u1))
    
    ;; Update member usage stats
    (update-member-usage-stats tx-sender duration-blocks total-cost)
    
    (ok current-booking-id)
  )
)

;; Start using booked resource
(define-public (start-resource-usage (booking-id uint))
  (let
    (
      (booking-data (unwrap! (map-get? bookings { booking-id: booking-id }) (err ERR-BOOKING-NOT-FOUND)))
    )
    (asserts! (is-eq (get member booking-data) tx-sender) (err ERR-NOT-AUTHORIZED))
    (asserts! (>= block-height (get start-block booking-data)) (err ERR-PAST-DATE))
    (asserts! (is-eq (get status booking-data) "confirmed") (err ERR-NOT-AUTHORIZED))
    
    ;; Update booking with actual start time
    (map-set bookings
      { booking-id: booking-id }
      (merge booking-data { 
        actual-start: (some block-height),
        status: "active"
      })
    )
    
    (ok true)
  )
)

;; End resource usage and return
(define-public (end-resource-usage (booking-id uint) (damage-reported bool))
  (let
    (
      (booking-data (unwrap! (map-get? bookings { booking-id: booking-id }) (err ERR-BOOKING-NOT-FOUND)))
      (resource-data (unwrap! (map-get? resources { resource-id: (get resource-id booking-data) }) (err ERR-RESOURCE-NOT-FOUND)))
    )
    (asserts! (is-eq (get member booking-data) tx-sender) (err ERR-NOT-AUTHORIZED))
    (asserts! (is-eq (get status booking-data) "active") (err ERR-NOT-AUTHORIZED))
    
    ;; Update booking with actual end time
    (map-set bookings
      { booking-id: booking-id }
      (merge booking-data { 
        actual-end: (some block-height),
        status: "completed",
        damage-reported: damage-reported
      })
    )
    
    ;; Return deposit if no damage reported
    (if (not damage-reported)
      (try! (as-contract (stx-transfer? (get deposit-paid booking-data) tx-sender (get member booking-data))))
      ;; If damage reported, deposit is retained for repairs
      (var-set resource-pool-balance (+ (var-get resource-pool-balance) (get deposit-paid booking-data)))
    )
    
    ;; Update resource usage hours
    (let
      (
        (usage-hours (/ (- (unwrap-panic (get actual-end booking-data)) (unwrap-panic (get actual-start booking-data))) u6))
      )
      (map-set resources
        { resource-id: (get resource-id booking-data) }
        (merge resource-data { 
          total-usage-hours: (+ (get total-usage-hours resource-data) usage-hours)
        })
      )
    )
    
    (ok true)
  )
)

;; Initialize bulk purchase coordination
(define-public (create-bulk-purchase
  (purchase-id uint)
  (item-name (string-ascii 100))
  (description (string-ascii 300))
  (unit-price uint)
  (min-quantity uint)
  (deadline uint)
)
  (let
    (
      (total-estimated-cost (* unit-price min-quantity))
    )
    (asserts! (> deadline block-height) (err ERR-PAST-DATE))
    
    (map-set bulk-purchases
      { purchase-id: purchase-id }
      {
        item-name: item-name,
        description: description,
        unit-price: unit-price,
        min-quantity: min-quantity,
        current-commitments: u0,
        deadline: deadline,
        coordinator: tx-sender,
        status: "open",
        total-cost: total-estimated-cost
      }
    )
    
    (ok true)
  )
)

;; Commit to bulk purchase
(define-public (commit-to-bulk-purchase (purchase-id uint) (quantity uint))
  (let
    (
      (purchase-data (unwrap! (map-get? bulk-purchases { purchase-id: purchase-id }) (err ERR-RESOURCE-NOT-FOUND)))
      (commitment-amount (* quantity (get unit-price purchase-data)))
      (existing-commitment (map-get? purchase-commitments { purchase-id: purchase-id, member: tx-sender }))
    )
    (asserts! (is-eq (get status purchase-data) "open") (err ERR-NOT-AUTHORIZED))
    (asserts! (> (get deadline purchase-data) block-height) (err ERR-PAST-DATE))
    (asserts! (>= (stx-get-balance tx-sender) commitment-amount) (err ERR-INSUFFICIENT-BALANCE))
    (asserts! (is-none existing-commitment) (err ERR-RESOURCE-ALREADY-EXISTS))
    
    ;; Transfer commitment amount
    (try! (stx-transfer? commitment-amount tx-sender (as-contract tx-sender)))
    
    ;; Record commitment
    (map-set purchase-commitments
      { purchase-id: purchase-id, member: tx-sender }
      {
        quantity: quantity,
        committed-amount: commitment-amount,
        paid: true
      }
    )
    
    ;; Update bulk purchase totals
    (map-set bulk-purchases
      { purchase-id: purchase-id }
      (merge purchase-data { 
        current-commitments: (+ (get current-commitments purchase-data) quantity)
      })
    )
    
    (ok true)
  )
)

;; Create seasonal resource plan
(define-public (create-seasonal-plan
  (season (string-ascii 20))
  (category (string-ascii 50))
  (expected-demand uint)
  (recommended-inventory uint)
  (estimated-cost uint)
  (priority-level uint)
)
  (begin
    (map-set seasonal-plans
      { season: season, resource-category: category }
      {
        expected-demand: expected-demand,
        recommended-inventory: recommended-inventory,
        estimated-cost: estimated-cost,
        priority-level: priority-level
      }
    )
    
    (ok true)
  )
)

;; Update resource condition and maintenance
(define-public (update-resource-condition 
  (resource-id uint)
  (new-condition (string-ascii 20))
  (maintenance-performed bool)
)
  (let
    (
      (resource-data (unwrap! (map-get? resources { resource-id: resource-id }) (err ERR-RESOURCE-NOT-FOUND)))
    )
    (asserts! (is-eq (get owner resource-data) tx-sender) (err ERR-NOT-AUTHORIZED))
    
    (map-set resources
      { resource-id: resource-id }
      (merge resource-data {
        condition: new-condition,
        last-maintenance: (if maintenance-performed block-height (get last-maintenance resource-data)),
        available: (not (is-eq new-condition "damaged"))
      })
    )
    
    (ok true)
  )
)

;; =============================================================================
;; Private Functions
;; =============================================================================

(define-private (update-member-usage-stats (member principal) (duration-blocks uint) (cost uint))
  (let
    (
      (current-stats (get-member-usage-stats member))
      (hours-used (/ duration-blocks u6))
    )
    (map-set member-usage-stats
      { member: member }
      {
        total-bookings: (+ (get total-bookings current-stats) u1),
        total-hours-used: (+ (get total-hours-used current-stats) hours-used),
        total-spent: (+ (get total-spent current-stats) cost),
        reliability-score: (get reliability-score current-stats),
        damage-incidents: (get damage-incidents current-stats),
        late-returns: (get late-returns current-stats)
      }
    )
  )
)
