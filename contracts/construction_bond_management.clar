;; title: construction_bond_management
;; version: 1.0.0
;; summary: Smart contract for Construction Bond Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-BOND-ACTIVE u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-bonds uint u0)

(define-map bonds
  { bond-id: uint }
  { contractor: principal, project-name: (string-ascii 100), bond-amount: uint, created-at: uint, released-at: uint, status: (string-ascii 20) }
)

(define-map bond-claims
  { claim-id: uint }
  { bond-id: uint, claimant: principal, claim-amount: uint, claim-reason: (string-ascii 200), approved: bool, timestamp: uint }
)

(define-map contractor-balances
  { contractor: principal }
  { balance: uint }
)

(define-read-only (get-bond (bond-id uint))
  (map-get? bonds { bond-id: bond-id })
)

(define-read-only (get-contractor-balance (contractor principal))
  (default-to { balance: u0 } (map-get? contractor-balances { contractor: contractor }))
)

(define-read-only (get-total-bonds-count)
  (var-get total-bonds)
)

(define-public (create-bond (contractor principal) (project-name (string-ascii 100)) (bond-amount uint))
  (if (> bond-amount u0)
    (let ((bond-id (+ (var-get total-bonds) u1)))
      (map-set bonds
        { bond-id: bond-id }
        { contractor: contractor, project-name: project-name, bond-amount: bond-amount, created-at: burn-block-height, released-at: u0, status: "active" }
      )
      (var-set total-bonds bond-id)
      (ok bond-id)
    )
    (err ERR-INVALID-AMOUNT)
  )
)

(define-public (deposit-bond-amount (bond-id uint) (amount uint))
  (let ((bond (map-get? bonds { bond-id: bond-id })))
    (if (is-some bond)
      (if (> amount u0)
        (let ((current-balance (get balance (get-contractor-balance (get contractor (unwrap-panic bond))))))
          (map-set contractor-balances
            { contractor: (get contractor (unwrap-panic bond)) }
            { balance: (+ current-balance amount) }
          )
          (ok amount)
        )
        (err ERR-INVALID-AMOUNT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (release-bond (bond-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((bond (map-get? bonds { bond-id: bond-id })))
      (if (is-some bond)
        (let ((bond-data (unwrap-panic bond)))
          (if (is-eq (get status bond-data) "active")
            (begin
              (map-set bonds
                { bond-id: bond-id }
                { contractor: (get contractor bond-data), project-name: (get project-name bond-data), bond-amount: (get bond-amount bond-data), created-at: (get created-at bond-data), released-at: burn-block-height, status: "released" }
              )
              (ok (get bond-amount bond-data))
            )
            (err ERR-BOND-ACTIVE)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (file-claim (bond-id uint) (claim-amount uint) (reason (string-ascii 200)))
  (let ((claim-id (+ (var-get total-bonds) u1)))
    (if (> claim-amount u0)
      (begin
        (map-set bond-claims
          { claim-id: claim-id }
          { bond-id: bond-id, claimant: tx-sender, claim-amount: claim-amount, claim-reason: reason, approved: false, timestamp: burn-block-height }
        )
        (ok claim-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (approve-claim (claim-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((claim (map-get? bond-claims { claim-id: claim-id })))
      (if (is-some claim)
        (begin
          (map-set bond-claims
            { claim-id: claim-id }
            { bond-id: (get bond-id (unwrap-panic claim)), claimant: (get claimant (unwrap-panic claim)), claim-amount: (get claim-amount (unwrap-panic claim)), claim-reason: (get claim-reason (unwrap-panic claim)), approved: true, timestamp: (get timestamp (unwrap-panic claim)) }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)
