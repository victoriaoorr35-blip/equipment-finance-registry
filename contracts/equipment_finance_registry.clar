;; title: equipment_finance_registry
;; version: 1.0.0
;; summary: Smart contract for Equipment Finance Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u422)

(define-data-var next-equipment-id uint u0)
(define-data-var total-financed-value uint u0)

(define-map equipment
  { id: uint }
  {
    owner: principal,
    asset-description: (string-ascii 100),
    purchase-price: uint,
    financed-amount: uint,
    lender: principal,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map financings
  { equipment-id: uint, lender: principal }
  {
    loan-amount: uint,
    interest-rate: uint,
    monthly-payment: uint,
    months-remaining: uint,
    default-count: uint
  }
)

(define-map equipment-owner
  { owner: principal, index: uint }
  { equipment-id: uint }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

(define-read-only (get-financing (equipment-id uint) (lender principal))
  (map-get? financings { equipment-id: equipment-id, lender: lender })
)

(define-read-only (get-total-financed)
  (ok (var-get total-financed-value))
)

(define-public (register-equipment
  (description (string-ascii 100))
  (purchase-price uint)
  (financed-amount uint)
  (lender principal)
)
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (if (> financed-amount purchase-price)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set equipment
          { id: equipment-id }
          {
            owner: tx-sender,
            asset-description: description,
            purchase-price: purchase-price,
            financed-amount: financed-amount,
            lender: lender,
            status: "active",
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (var-set next-equipment-id (+ equipment-id u1))
        (var-set total-financed-value (+ (var-get total-financed-value) financed-amount))
        (ok equipment-id)
      )
    )
  )
)

(define-public (record-financing
  (equipment-id uint)
  (loan-amount uint)
  (interest-rate uint)
  (monthly-payment uint)
  (months-remaining uint)
)
  (let
    (
      (equipment-data (map-get? equipment { id: equipment-id }))
    )
    (match equipment-data
      equipment-rec
        (if (not (is-eq (get lender equipment-rec) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set financings
              { equipment-id: equipment-id, lender: tx-sender }
              {
                loan-amount: loan-amount,
                interest-rate: interest-rate,
                monthly-payment: monthly-payment,
                months-remaining: months-remaining,
                default-count: u0
              }
            )
            (ok true)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-equipment-status (equipment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (equipment-data (map-get? equipment { id: equipment-id }))
    )
    (match equipment-data
      equipment-rec
        (if (not (is-eq (get owner equipment-rec) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set equipment
              { id: equipment-id }
              (merge equipment-rec { status: new-status, updated-at: burn-block-height })
            )
            (ok true)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-default (equipment-id uint) (lender principal))
  (let
    (
      (financing-data (map-get? financings { equipment-id: equipment-id, lender: lender }))
    )
    (match financing-data
      financing-rec
        (if (not (is-eq lender tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set financings
              { equipment-id: equipment-id, lender: lender }
              (merge financing-rec { default-count: (+ (get default-count financing-rec) u1) })
            )
            (ok true)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (retire-equipment (equipment-id uint))
  (let
    (
      (equipment-data (map-get? equipment { id: equipment-id }))
    )
    (match equipment-data
      equipment-rec
        (if (not (is-eq (get owner equipment-rec) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set equipment
              { id: equipment-id }
              (merge equipment-rec { status: "retired", updated-at: burn-block-height })
            )
            (ok true)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)
