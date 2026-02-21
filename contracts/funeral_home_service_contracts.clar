;; title: funeral_home_service_contracts
;; version: 1.0.0
;; summary: Smart contract for Funeral Home Service Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-PAID u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map service-contracts
  { contract-id: uint }
  {
    deceased-name: (string-ascii 100),
    service-type: (string-ascii 50),
    family-address: principal,
    total-cost: uint,
    paid-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    scheduled-date: uint
  }
)

(define-map contract-payments
  { contract-id: uint, payment-index: uint }
  {
    amount: uint,
    paid-at: uint,
    payer: principal
  }
)

(define-data-var next-contract-id uint u1)
(define-data-var total-revenue uint u0)

(define-public (create-service-contract (deceased-name (string-ascii 100)) (service-type (string-ascii 50)) (family-address principal) (total-cost uint) (scheduled-date uint))
  (let ((contract-id (var-get next-contract-id)))
    (map-set service-contracts
      { contract-id: contract-id }
      {
        deceased-name: deceased-name,
        service-type: service-type,
        family-address: family-address,
        total-cost: total-cost,
        paid-amount: u0,
        status: "pending",
        created-at: burn-block-height,
        scheduled-date: scheduled-date
      }
    )
    (var-set next-contract-id (+ contract-id u1))
    (ok contract-id)
  )
)

(define-public (record-payment (contract-id uint) (payment-amount uint))
  (let (
    (contract (map-get? service-contracts { contract-id: contract-id }))
    (current-paid (default-to u0 (get paid-amount contract)))
  )
    (if (is-none contract)
      (err ERR-NOT-FOUND)
      (let ((updated-paid (+ current-paid payment-amount)))
        (map-set service-contracts
          { contract-id: contract-id }
          (merge (unwrap-panic contract) { paid-amount: updated-paid })
        )
        (var-set total-revenue (+ (var-get total-revenue) payment-amount))
        (ok true)
      )
    )
  )
)

(define-public (update-contract-status (contract-id uint) (new-status (string-ascii 20)))
  (let ((contract (map-get? service-contracts { contract-id: contract-id })))
    (if (is-none contract)
      (err ERR-NOT-FOUND)
      (begin
        (map-set service-contracts
          { contract-id: contract-id }
          (merge (unwrap-panic contract) { status: new-status })
        )
        (ok true)
      )
    )
  )
)

(define-public (complete-service (contract-id uint))
  (let ((contract (map-get? service-contracts { contract-id: contract-id })))
    (if (is-none contract)
      (err ERR-NOT-FOUND)
      (let ((c (unwrap-panic contract)))
        (if (< (get paid-amount c) (get total-cost c))
          (err ERR-INVALID-STATUS)
          (begin
            (map-set service-contracts
              { contract-id: contract-id }
              (merge c { status: "completed" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-contract-details (contract-id uint))
  (map-get? service-contracts { contract-id: contract-id })
)

(define-read-only (get-payment-balance (contract-id uint))
  (let ((contract (map-get? service-contracts { contract-id: contract-id })))
    (if (is-none contract)
      (ok u0)
      (ok (- (get total-cost (unwrap-panic contract)) (get paid-amount (unwrap-panic contract))))
    )
  )
)

(define-read-only (get-total-revenue)
  (var-get total-revenue)
)
