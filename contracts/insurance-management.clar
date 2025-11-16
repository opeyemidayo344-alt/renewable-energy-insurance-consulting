(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1001))
(define-constant ERR_INVALID_ID (err u1002))
(define-constant ERR_CLAIM_DENIED (err u1003))

(define-map coverage-policies
  { policy-id: uint }
  {
    client-name: (string-ascii 64),
    energy-facility: (string-ascii 128),
    coverage-type: (string-ascii 64),
    premium-amount: uint,
    coverage-limit: uint
  }
)

(define-map placement-records
  { placement-id: uint }
  {
    policy-id: uint,
    broker: (string-ascii 64),
    placement-date: uint,
    commission: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claim-amount: uint,
    claim-status: (string-ascii 32),
    claim-date: uint
  }
)

(define-map loss-prevention
  { prevention-id: uint }
  {
    facility-id: (string-ascii 128),
    risk-type: (string-ascii 64),
    mitigation-action: (string-ascii 256),
    priority: uint
  }
)

(define-data-var next-policy-id uint u0)
(define-data-var next-placement-id uint u0)
(define-data-var next-claim-id uint u0)
(define-data-var next-prevention-id uint u0)
(define-data-var total-premium-collected uint u0)
(define-data-var total-claims-paid uint u0)

(define-public (create-coverage-policy (client-name (string-ascii 64)) (facility (string-ascii 128)) (cov-type (string-ascii 64)) (premium uint) (limit uint))
  (begin
    (asserts! (and (> premium u0) (> limit u0)) (err u1004))
    (let ((policy-id (var-get next-policy-id)))
      (map-set coverage-policies
        { policy-id: policy-id }
        {
          client-name: client-name,
          energy-facility: facility,
          coverage-type: cov-type,
          premium-amount: premium,
          coverage-limit: limit
        }
      )
      (var-set next-policy-id (+ policy-id u1))
      (var-set total-premium-collected (+ (var-get total-premium-collected) premium))
      (ok policy-id)
    )
  )
)

(define-public (record-policy-placement (policy-id uint) (broker (string-ascii 64)) (commission uint))
  (begin
    (asserts! (is-some (map-get? coverage-policies { policy-id: policy-id })) ERR_INVALID_ID)
    (let ((placement-id (var-get next-placement-id)))
      (map-set placement-records
        { placement-id: placement-id }
        {
          policy-id: policy-id,
          broker: broker,
          placement-date: u0,
          commission: commission
        }
      )
      (var-set next-placement-id (+ placement-id u1))
      (ok placement-id)
    )
  )
)

(define-public (file-claim (policy-id uint) (amount uint))
  (begin
    (asserts! (is-some (map-get? coverage-policies { policy-id: policy-id })) ERR_INVALID_ID)
    (let ((claim-id (var-get next-claim-id)))
      (let ((policy (unwrap! (map-get? coverage-policies { policy-id: policy-id }) ERR_INVALID_ID)))
        (asserts! (<= amount (get coverage-limit policy)) ERR_CLAIM_DENIED)
        (map-set claims
          { claim-id: claim-id }
          {
            policy-id: policy-id,
            claim-amount: amount,
            claim-status: "pending",
            claim-date: u0
          }
        )
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
      )
    )
  )
)

(define-public (approve-claim (claim-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (let ((claim (map-get? claims { claim-id: claim-id })))
      (asserts! (is-some claim) ERR_INVALID_ID)
      (let ((unwrapped-claim (unwrap! claim ERR_INVALID_ID)))
        (map-set claims
          { claim-id: claim-id }
          (merge unwrapped-claim { claim-status: "approved" })
        )
        (var-set total-claims-paid (+ (var-get total-claims-paid) (get claim-amount unwrapped-claim)))
        (ok true)
      )
    )
  )
)

(define-public (record-loss-prevention (facility-id (string-ascii 128)) (risk-type (string-ascii 64)) (mitigation (string-ascii 256)) (priority uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (let ((prevention-id (var-get next-prevention-id)))
      (map-set loss-prevention
        { prevention-id: prevention-id }
        {
          facility-id: facility-id,
          risk-type: risk-type,
          mitigation-action: mitigation,
          priority: priority
        }
      )
      (var-set next-prevention-id (+ prevention-id u1))
      (ok prevention-id)
    )
  )
)

(define-read-only (get-coverage-policy (policy-id uint))
  (map-get? coverage-policies { policy-id: policy-id })
)

(define-read-only (get-placement-record (placement-id uint))
  (map-get? placement-records { placement-id: placement-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-loss-prevention (prevention-id uint))
  (map-get? loss-prevention { prevention-id: prevention-id })
)

(define-read-only (get-risk-management-status)
  {
    total-policies: (var-get next-policy-id),
    total-placements: (var-get next-placement-id),
    total-claims: (var-get next-claim-id),
    total-preventions: (var-get next-prevention-id),
    total-premium-collected: (var-get total-premium-collected),
    total-claims-paid: (var-get total-claims-paid)
  }
)

