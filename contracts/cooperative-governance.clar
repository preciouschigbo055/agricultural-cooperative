;; Agricultural Cooperative Governance Contract
;; This contract manages democratic governance, member management, and voting mechanisms

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED u1001)
(define-constant ERR-MEMBER-NOT-FOUND u1002)
(define-constant ERR-MEMBER-ALREADY-EXISTS u1003)
(define-constant ERR-PROPOSAL-NOT-FOUND u1004)
(define-constant ERR-PROPOSAL-EXPIRED u1005)
(define-constant ERR-ALREADY-VOTED u1006)
(define-constant ERR-INSUFFICIENT-SHARES u1007)
(define-constant ERR-VOTING-PERIOD-ENDED u1008)
(define-constant ERR-PROPOSAL-NOT-ACTIVE u1009)
(define-constant ERR-MINIMUM-DEPOSIT-NOT-MET u1010)

(define-constant MINIMUM-VOTING-PERIOD u144)
(define-constant MAXIMUM-VOTING-PERIOD u1008)
(define-constant MINIMUM-PROPOSAL-DEPOSIT u100000)
(define-constant QUORUM-PERCENTAGE u30)

(define-data-var next-member-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var total-shares uint u0)
(define-data-var cooperative-treasury uint u0)

;; Member information
(define-map members
  { member-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    shares-owned: uint,
    join-date: uint,
    active: bool,
    voting-power: uint
  }
)

;; Address to member ID mapping
(define-map member-addresses
  { address: principal }
  { member-id: uint }
)

;; Proposal information
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    abstain-votes: uint,
    total-votes: uint,
    executed: bool,
    deposit: uint,
    quorum-met: bool
  }
)

;; Voting records
(define-map votes
  { proposal-id: uint, member-id: uint }
  {
    vote: (string-ascii 10),
    voting-power-used: uint,
    vote-block: uint
  }
)

;; Member roles and permissions
(define-map member-roles
  { member-id: uint }
  {
    is-admin: bool,
    is-treasurer: bool,
    is-secretary: bool,
    can-create-proposals: bool
  }
)

;; Read-only functions
(define-read-only (get-member-info (member-id uint))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-member-by-address (address principal))
  (match (map-get? member-addresses { address: address })
    member-data (map-get? members { member-id: (get member-id member-data) })
    none
  )
)

(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote-info (proposal-id uint) (member-id uint))
  (map-get? votes { proposal-id: proposal-id, member-id: member-id })
)

(define-read-only (get-member-roles (member-id uint))
  (default-to 
    { is-admin: false, is-treasurer: false, is-secretary: false, can-create-proposals: false }
    (map-get? member-roles { member-id: member-id })
  )
)

(define-read-only (get-cooperative-stats)
  {
    total-members: (var-get total-members),
    total-shares: (var-get total-shares),
    treasury: (var-get cooperative-treasury),
    next-member-id: (var-get next-member-id),
    next-proposal-id: (var-get next-proposal-id)
  }
)

(define-read-only (calculate-quorum (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal-data 
      (let 
        (
          (total-voting-power (var-get total-shares))
          (required-votes (/ (* total-voting-power QUORUM-PERCENTAGE) u100))
        )
        {
          total-votes: (get total-votes proposal-data),
          required-votes: required-votes,
          quorum-met: (>= (get total-votes proposal-data) required-votes)
        }
      )
    { total-votes: u0, required-votes: u0, quorum-met: false }
  )
)

(define-read-only (is-proposal-active (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal-data
      (and 
        (<= (get start-block proposal-data) block-height)
        (>= (get end-block proposal-data) block-height)
        (not (get executed proposal-data))
      )
    false
  )
)

;; Register new cooperative member
(define-public (register-member (name (string-ascii 50)) (initial-shares uint))
  (let
    (
      (current-member-id (var-get next-member-id))
      (existing-member (map-get? member-addresses { address: tx-sender }))
    )
    (asserts! (is-none existing-member) (err ERR-MEMBER-ALREADY-EXISTS))
    (asserts! (> initial-shares u0) (err ERR-INSUFFICIENT-SHARES))
    
    (map-set members
      { member-id: current-member-id }
      {
        address: tx-sender,
        name: name,
        shares-owned: initial-shares,
        join-date: block-height,
        active: true,
        voting-power: initial-shares
      }
    )
    
    (map-set member-addresses
      { address: tx-sender }
      { member-id: current-member-id }
    )
    
    (map-set member-roles
      { member-id: current-member-id }
      { is-admin: false, is-treasurer: false, is-secretary: false, can-create-proposals: true }
    )
    
    (var-set next-member-id (+ current-member-id u1))
    (var-set total-members (+ (var-get total-members) u1))
    (var-set total-shares (+ (var-get total-shares) initial-shares))
    
    (ok current-member-id)
  )
)

;; Create a new proposal
(define-public (create-proposal 
  (title (string-ascii 100)) 
  (description (string-ascii 500))
  (proposal-type (string-ascii 20))
  (voting-period uint)
)
  (let
    (
      (current-proposal-id (var-get next-proposal-id))
      (member-data (unwrap! (get-member-by-address tx-sender) (err ERR-MEMBER-NOT-FOUND)))
      (member-id (unwrap! (get member-id (map-get? member-addresses { address: tx-sender })) (err ERR-MEMBER-NOT-FOUND)))
      (roles (get-member-roles member-id))
      (end-block (+ block-height MINIMUM-VOTING-PERIOD))
    )
    (asserts! (get active member-data) (err ERR-NOT-AUTHORIZED))
    (asserts! (get can-create-proposals roles) (err ERR-NOT-AUTHORIZED))
    (asserts! (>= (stx-get-balance tx-sender) MINIMUM-PROPOSAL-DEPOSIT) (err ERR-MINIMUM-DEPOSIT-NOT-MET))
    
    (try! (stx-transfer? MINIMUM-PROPOSAL-DEPOSIT tx-sender (as-contract tx-sender)))
    
    (map-set proposals
      { proposal-id: current-proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        start-block: block-height,
        end-block: end-block,
        yes-votes: u0,
        no-votes: u0,
        abstain-votes: u0,
        total-votes: u0,
        executed: false,
        deposit: MINIMUM-PROPOSAL-DEPOSIT,
        quorum-met: false
      }
    )
    
    (var-set next-proposal-id (+ current-proposal-id u1))
    (ok current-proposal-id)
  )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote (string-ascii 10)))
  (let
    (
      (member-data (unwrap! (get-member-by-address tx-sender) (err ERR-MEMBER-NOT-FOUND)))
      (member-id (unwrap! (get member-id (map-get? member-addresses { address: tx-sender })) (err ERR-MEMBER-NOT-FOUND)))
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) (err ERR-PROPOSAL-NOT-FOUND)))
      (existing-vote (map-get? votes { proposal-id: proposal-id, member-id: member-id }))
      (voting-power (get voting-power member-data))
    )
    (asserts! (get active member-data) (err ERR-NOT-AUTHORIZED))
    (asserts! (is-none existing-vote) (err ERR-ALREADY-VOTED))
    (asserts! (is-proposal-active proposal-id) (err ERR-PROPOSAL-NOT-ACTIVE))
    
    ;; Record the vote
    (map-set votes
      { proposal-id: proposal-id, member-id: member-id }
      {
        vote: vote,
        voting-power-used: voting-power,
        vote-block: block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals 
      { proposal-id: proposal-id } 
      (merge proposal-data 
        {
          yes-votes: (if (is-eq vote "yes") (+ (get yes-votes proposal-data) voting-power) (get yes-votes proposal-data)),
          no-votes: (if (is-eq vote "no") (+ (get no-votes proposal-data) voting-power) (get no-votes proposal-data)),
          abstain-votes: (if (and (not (is-eq vote "yes")) (not (is-eq vote "no"))) (+ (get abstain-votes proposal-data) voting-power) (get abstain-votes proposal-data)),
          total-votes: (+ (get total-votes proposal-data) voting-power)
        }
      )
    )
    
    (ok true)
  )
)

;; Execute a proposal after voting period ends
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) (err ERR-PROPOSAL-NOT-FOUND)))
      (quorum-data (calculate-quorum proposal-id))
    )
    (asserts! (> block-height (get end-block proposal-data)) (err ERR-VOTING-PERIOD-ENDED))
    (asserts! (not (get executed proposal-data)) (err ERR-PROPOSAL-NOT-ACTIVE))
    (asserts! (get quorum-met quorum-data) (err ERR-NOT-AUTHORIZED))
    (asserts! (> (get yes-votes proposal-data) (get no-votes proposal-data)) (err ERR-NOT-AUTHORIZED))
    
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data { executed: true, quorum-met: true })
    )
    
    (try! (as-contract (stx-transfer? (get deposit proposal-data) tx-sender (get proposer proposal-data))))
    
    (ok true)
  )
)

;; Update member shares (admin function)
(define-public (update-member-shares (member-id uint) (new-shares uint))
  (let
    (
      (admin-member-id (unwrap! (get member-id (map-get? member-addresses { address: tx-sender })) (err ERR-NOT-AUTHORIZED)))
      (admin-roles (get-member-roles admin-member-id))
      (member-data (unwrap! (map-get? members { member-id: member-id }) (err ERR-MEMBER-NOT-FOUND)))
      (old-shares (get shares-owned member-data))
    )
    (asserts! (get is-admin admin-roles) (err ERR-NOT-AUTHORIZED))
    (asserts! (> new-shares u0) (err ERR-INSUFFICIENT-SHARES))
    
    (map-set members
      { member-id: member-id }
      (merge member-data { shares-owned: new-shares, voting-power: new-shares })
    )
    
    (var-set total-shares (+ (- (var-get total-shares) old-shares) new-shares))
    
    (ok true)
  )
)
