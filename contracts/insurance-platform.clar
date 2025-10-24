(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-claimed (err u104))

(define-map event-policies
  { policy-id: uint }
  {
    event-organizer: principal,
    event-name: (string-ascii 100),
    event-date: uint,
    venue: (string-ascii 100),
    coverage-amount: uint,
    premium: uint,
    risk-score: uint,
    policy-type: (string-ascii 50),
    active: bool,
    created-at: uint
  }
)

(define-map risk-assessments
  { policy-id: uint }
  {
    weather-risk: uint,
    venue-capacity: uint,
    artist-tier: uint,
    historical-claims: uint,
    total-risk-score: uint,
    assessed-by: principal,
    assessed-at: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-reason: (string-ascii 200),
    status: (string-ascii 20),
    filed-at: uint,
    resolved-at: uint,
    approved-amount: uint
  }
)

(define-map brokers
  { broker: principal }
  { active: bool, policies-written: uint }
)

(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)

(define-public (register-broker)
  (begin
    (map-set brokers
      { broker: tx-sender }
      { active: true, policies-written: u0 }
    )
    (ok true)
  )
)

(define-public (create-policy (event-name (string-ascii 100)) (event-date uint) (venue (string-ascii 100)) (coverage-amount uint) (policy-type (string-ascii 50)))
  (let
    (
      (policy-id (var-get next-policy-id))
      (premium (/ (* coverage-amount u5) u100))
    )
    (asserts! (> coverage-amount u0) err-invalid-amount)
    (map-set event-policies
      { policy-id: policy-id }
      {
        event-organizer: tx-sender,
        event-name: event-name,
        event-date: event-date,
        venue: venue,
        coverage-amount: coverage-amount,
        premium: premium,
        risk-score: u0,
        policy-type: policy-type,
        active: false,
        created-at: stacks-block-height
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

(define-public (assess-risk (policy-id uint) (weather-risk uint) (venue-capacity uint) (artist-tier uint) (historical-claims uint))
  (let
    (
      (policy (unwrap! (map-get? event-policies { policy-id: policy-id }) err-not-found))
      (total-risk (+ (+ (+ weather-risk venue-capacity) artist-tier) historical-claims))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set risk-assessments
      { policy-id: policy-id }
      {
        weather-risk: weather-risk,
        venue-capacity: venue-capacity,
        artist-tier: artist-tier,
        historical-claims: historical-claims,
        total-risk-score: total-risk,
        assessed-by: tx-sender,
        assessed-at: stacks-block-height
      }
    )
    (ok (map-set event-policies
      { policy-id: policy-id }
      (merge policy { risk-score: total-risk, active: true })
    ))
  )
)

(define-public (pay-premium (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? event-policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get event-organizer policy)) err-unauthorized)
    (asserts! (get active policy) err-not-found)
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) (get premium policy)))
    (ok true)
  )
)

(define-public (file-claim (policy-id uint) (claim-amount uint) (claim-reason (string-ascii 200)))
  (let
    (
      (claim-id (var-get next-claim-id))
      (policy (unwrap! (map-get? event-policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get event-organizer policy)) err-unauthorized)
    (asserts! (get active policy) err-not-found)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-invalid-amount)
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-reason: claim-reason,
        status: "pending",
        filed-at: stacks-block-height,
        resolved-at: u0,
        approved-amount: u0
      }
    )
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (approve-claim (claim-id uint) (approved-amount uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) "pending") err-already-claimed)
    (asserts! (<= approved-amount (get claim-amount claim)) err-invalid-amount)
    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: "approved", approved-amount: approved-amount, resolved-at: stacks-block-height })
    )
    (var-set total-claims-paid (+ (var-get total-claims-paid) approved-amount))
    (ok true)
  )
)

(define-read-only (get-policy (policy-id uint))
  (ok (map-get? event-policies { policy-id: policy-id }))
)

(define-read-only (get-risk-assessment (policy-id uint))
  (ok (map-get? risk-assessments { policy-id: policy-id }))
)

(define-read-only (get-claim (claim-id uint))
  (ok (map-get? claims { claim-id: claim-id }))
)

(define-read-only (get-broker-info (broker principal))
  (ok (map-get? brokers { broker: broker }))
)

(define-read-only (get-total-claims-paid)
  (ok (var-get total-claims-paid))
)

