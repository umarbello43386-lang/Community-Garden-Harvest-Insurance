;; title: community-garden-claims
;; version: 1.0.0
;; summary: Automated compensation for crop losses and garden infrastructure damage
;; description: Smart contract for processing insurance claims, community voting, and payout distribution

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_CLAIM (err u301))
(define-constant ERR_CLAIM_NOT_FOUND (err u302))
(define-constant ERR_INSUFFICIENT_PREMIUM (err u303))
(define-constant ERR_CLAIM_EXPIRED (err u304))
(define-constant ERR_ALREADY_VOTED (err u305))
(define-constant ERR_VOTING_CLOSED (err u306))
(define-constant ERR_INSUFFICIENT_FUNDS (err u307))
(define-constant ERR_ALREADY_PROCESSED (err u308))

;; Claim types
(define-constant CLAIM_CROP_THEFT "crop-theft")
(define-constant CLAIM_VANDALISM "vandalism")
(define-constant CLAIM_WEATHER_DAMAGE "weather-damage")
(define-constant CLAIM_EQUIPMENT_THEFT "equipment-theft")

;; Claim status
(define-constant STATUS_SUBMITTED "submitted")
(define-constant STATUS_UNDER_REVIEW "under-review")
(define-constant STATUS_APPROVED "approved")
(define-constant STATUS_REJECTED "rejected")
(define-constant STATUS_PAID "paid")

;; Coverage limits
(define-constant MAX_CLAIM_AMOUNT u50000000000) ;; 50,000 STX
(define-constant MIN_CLAIM_AMOUNT u1000000) ;; 1 STX
(define-constant VOTING_PERIOD_BLOCKS u1440) ;; ~10 days
(define-constant MINIMUM_VOTES_REQUIRED u3)

;; data vars
(define-data-var insurance-pool uint u0)
(define-data-var total-claims uint u0)
(define-data-var total-payouts uint u0)
(define-data-var premium-rate uint u10) ;; 10% of garden value
(define-data-var claims-admin principal CONTRACT_OWNER)
(define-data-var community-fund uint u0)

;; data maps
(define-map insurance-policies
  { garden-id: uint }
  {
    policy-holder: principal,
    coverage-amount: uint,
    premium-paid: uint,
    premium-due-date: uint,
    active: bool,
    policy-start: uint,
    policy-end: uint,
    claims-made: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    garden-id: uint,
    claimant: principal,
    claim-type: (string-ascii 50),
    description: (string-ascii 1000),
    damage-amount: uint,
    requested-compensation: uint,
    submission-date: uint,
    incident-date: uint,
    status: (string-ascii 20),
    evidence-hash: (buff 32),
    assessor-notes: (optional (string-ascii 500)),
    final-payout: uint
  }
)

(define-map claim-votes
  {
    claim-id: uint,
    voter: principal
  }
  {
    vote: bool,
    vote-weight: uint,
    vote-timestamp: uint,
    justification: (string-ascii 300)
  }
)

(define-map claim-voting-stats
  { claim-id: uint }
  {
    total-votes: uint,
    yes-votes: uint,
    no-votes: uint,
    voting-deadline: uint,
    voting-closed: bool,
    final-decision: (optional bool)
  }
)

(define-map damage-assessments
  { claim-id: uint }
  {
    assessor: principal,
    assessment-date: uint,
    damage-severity: uint,
    replacement-cost: uint,
    depreciation-factor: uint,
    final-assessment: uint,
    assessment-notes: (string-ascii 500)
  }
)

(define-map community-members
  { member: principal }
  {
    gardens-owned: uint,
    voting-weight: uint,
    reputation-score: uint,
    total-votes-cast: uint,
    member-since: uint,
    active: bool
  }
)

(define-map premium-payments
  {
    garden-id: uint,
    payment-id: uint
  }
  {
    amount: uint,
    payment-date: uint,
    payment-period: uint,
    transaction-id: (buff 32)
  }
)

;; public functions

(define-public (purchase-insurance 
  (garden-id uint) 
  (coverage-amount uint) 
  (policy-duration-blocks uint)
)
  (let ((premium-cost (/ (* coverage-amount (var-get premium-rate)) u100)))
    (asserts! (>= coverage-amount MIN_CLAIM_AMOUNT) ERR_INVALID_CLAIM)
    (asserts! (<= coverage-amount MAX_CLAIM_AMOUNT) ERR_INVALID_CLAIM)
    (try! (stx-transfer? premium-cost tx-sender (as-contract tx-sender)))
    (let ((policy-end (+ stacks-block-height policy-duration-blocks)))
      (map-set insurance-policies
        { garden-id: garden-id }
        {
          policy-holder: tx-sender,
          coverage-amount: coverage-amount,
          premium-paid: premium-cost,
          premium-due-date: policy-end,
          active: true,
          policy-start: stacks-block-height,
          policy-end: policy-end,
          claims-made: u0
        }
      )
      (var-set insurance-pool (+ (var-get insurance-pool) premium-cost))
      (ok garden-id)
    )
  )
)

(define-public (submit-claim 
  (garden-id uint) 
  (claim-type (string-ascii 50)) 
  (description (string-ascii 1000))
  (damage-amount uint) 
  (requested-compensation uint)
  (incident-date uint)
  (evidence-hash (buff 32))
)
  (let ((policy-opt (map-get? insurance-policies { garden-id: garden-id })))
    (asserts! (is-some policy-opt) ERR_UNAUTHORIZED)
    (let ((policy (unwrap-panic policy-opt)))
      (asserts! (is-eq (get policy-holder policy) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (get active policy) ERR_CLAIM_EXPIRED)
      (asserts! (<= requested-compensation (get coverage-amount policy)) ERR_INVALID_CLAIM)
      (let ((claim-id (+ (var-get total-claims) u1)))
        (map-set claims
          { claim-id: claim-id }
          {
            garden-id: garden-id,
            claimant: tx-sender,
            claim-type: claim-type,
            description: description,
            damage-amount: damage-amount,
            requested-compensation: requested-compensation,
            submission-date: stacks-block-height,
            incident-date: incident-date,
            status: STATUS_SUBMITTED,
            evidence-hash: evidence-hash,
            assessor-notes: none,
            final-payout: u0
          }
        )
        ;; Initialize voting
        (map-set claim-voting-stats
          { claim-id: claim-id }
          {
            total-votes: u0,
            yes-votes: u0,
            no-votes: u0,
            voting-deadline: (+ stacks-block-height VOTING_PERIOD_BLOCKS),
            voting-closed: false,
            final-decision: none
          }
        )
        ;; Update policy claims count
        (map-set insurance-policies
          { garden-id: garden-id }
          (merge policy { claims-made: (+ (get claims-made policy) u1) })
        )
        (var-set total-claims claim-id)
        (ok claim-id)
      )
    )
  )
)

(define-public (vote-on-claim (claim-id uint) (vote bool) (justification (string-ascii 300)))
  (let ((claim-opt (map-get? claims { claim-id: claim-id })))
    (asserts! (is-some claim-opt) ERR_CLAIM_NOT_FOUND)
    (let ((voting-stats-opt (map-get? claim-voting-stats { claim-id: claim-id })))
      (asserts! (is-some voting-stats-opt) ERR_CLAIM_NOT_FOUND)
      (let ((voting-stats (unwrap-panic voting-stats-opt)))
        (asserts! (not (get voting-closed voting-stats)) ERR_VOTING_CLOSED)
        (asserts! (< stacks-block-height (get voting-deadline voting-stats)) ERR_VOTING_CLOSED)
        (asserts! (is-none (map-get? claim-votes { claim-id: claim-id, voter: tx-sender })) ERR_ALREADY_VOTED)
        (let ((member-opt (map-get? community-members { member: tx-sender })))
          (let ((vote-weight (if (is-some member-opt) (get voting-weight (unwrap-panic member-opt)) u1)))
            (map-set claim-votes
              { claim-id: claim-id, voter: tx-sender }
              {
                vote: vote,
                vote-weight: vote-weight,
                vote-timestamp: stacks-block-height,
                justification: justification
              }
            )
            ;; Update voting statistics
            (let ((new-total (+ (get total-votes voting-stats) u1))
                  (new-yes (if vote (+ (get yes-votes voting-stats) vote-weight) (get yes-votes voting-stats)))
                  (new-no (if vote (get no-votes voting-stats) (+ (get no-votes voting-stats) vote-weight))))
              (map-set claim-voting-stats
                { claim-id: claim-id }
                (merge voting-stats {
                  total-votes: new-total,
                  yes-votes: new-yes,
                  no-votes: new-no
                })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (process-claim (claim-id uint))
  (let ((claim-opt (map-get? claims { claim-id: claim-id })))
    (asserts! (is-some claim-opt) ERR_CLAIM_NOT_FOUND)
    (let ((claim (unwrap-panic claim-opt)))
      (asserts! (not (is-eq (get status claim) STATUS_PAID)) ERR_ALREADY_PROCESSED)
      (let ((voting-stats-opt (map-get? claim-voting-stats { claim-id: claim-id })))
        (asserts! (is-some voting-stats-opt) ERR_CLAIM_NOT_FOUND)
        (let ((voting-stats (unwrap-panic voting-stats-opt)))
          (asserts! (or (get voting-closed voting-stats) (>= stacks-block-height (get voting-deadline voting-stats))) ERR_VOTING_CLOSED)
          (asserts! (>= (get total-votes voting-stats) MINIMUM_VOTES_REQUIRED) ERR_VOTING_CLOSED)
          (let ((approved (> (get yes-votes voting-stats) (get no-votes voting-stats))))
            (if approved
              (let ((payout-amount (get requested-compensation claim)))
                (asserts! (>= (var-get insurance-pool) payout-amount) ERR_INSUFFICIENT_FUNDS)
                (try! (as-contract (stx-transfer? payout-amount tx-sender (get claimant claim))))
                (map-set claims
                  { claim-id: claim-id }
                  (merge claim {
                    status: STATUS_PAID,
                    final-payout: payout-amount
                  })
                )
                (var-set insurance-pool (- (var-get insurance-pool) payout-amount))
                (var-set total-payouts (+ (var-get total-payouts) payout-amount))
                (ok payout-amount)
              )
              (begin
                (map-set claims
                  { claim-id: claim-id }
                  (merge claim { status: STATUS_REJECTED })
                )
                (ok u0)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (register-community-member (gardens-owned uint) (reputation-score uint))
  (begin
    (map-set community-members
      { member: tx-sender }
      {
        gardens-owned: gardens-owned,
        voting-weight: (+ u1 gardens-owned),
        reputation-score: reputation-score,
        total-votes-cast: u0,
        member-since: stacks-block-height,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (assess-damage 
  (claim-id uint) 
  (damage-severity uint) 
  (replacement-cost uint) 
  (depreciation-factor uint)
  (assessment-notes (string-ascii 500))
)
  (let ((claim-opt (map-get? claims { claim-id: claim-id })))
    (asserts! (is-some claim-opt) ERR_CLAIM_NOT_FOUND)
    (let ((final-assessment (- replacement-cost (/ (* replacement-cost depreciation-factor) u100))))
      (map-set damage-assessments
        { claim-id: claim-id }
        {
          assessor: tx-sender,
          assessment-date: stacks-block-height,
          damage-severity: damage-severity,
          replacement-cost: replacement-cost,
          depreciation-factor: depreciation-factor,
          final-assessment: final-assessment,
          assessment-notes: assessment-notes
        }
      )
      (ok final-assessment)
    )
  )
)

;; read only functions

(define-read-only (get-policy-info (garden-id uint))
  (map-get? insurance-policies { garden-id: garden-id })
)

(define-read-only (get-claim-details (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-voting-stats (claim-id uint))
  (map-get? claim-voting-stats { claim-id: claim-id })
)

(define-read-only (get-member-info (member principal))
  (map-get? community-members { member: member })
)

(define-read-only (get-damage-assessment (claim-id uint))
  (map-get? damage-assessments { claim-id: claim-id })
)

(define-read-only (get-insurance-pool-balance)
  (var-get insurance-pool)
)

(define-read-only (get-total-claims)
  (var-get total-claims)
)

(define-read-only (get-total-payouts)
  (var-get total-payouts)
)

(define-read-only (get-premium-rate)
  (var-get premium-rate)
)

;; private functions

(define-private (calculate-premium (coverage-amount uint))
  (/ (* coverage-amount (var-get premium-rate)) u100)
)

(define-private (is-policy-active (garden-id uint))
  (let ((policy-opt (map-get? insurance-policies { garden-id: garden-id })))
    (if (is-some policy-opt)
      (let ((policy (unwrap-panic policy-opt)))
        (and (get active policy) (< stacks-block-height (get policy-end policy)))
      )
      false
    )
  )
)

