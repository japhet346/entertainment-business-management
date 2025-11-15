(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT (err u103))

(define-data-var cfo principal tx-sender)
(define-data-var client-count uint u0)
(define-data-var transaction-count uint u0)

(define-map clients { id: uint } { name: (string-ascii 128), manager: principal, joined: uint, portfolio-value: uint })
(define-map accounting-records { id: uint } { client-id: uint, category: (string-ascii 64), amount: uint, date: uint })
(define-map tax-filings { client-id: uint } { filing-year: uint, status: (string-ascii 32), tax-liability: uint, prepared-date: uint })
(define-map investment-portfolio { id: uint } { client-id: uint, asset-type: (string-ascii 64), value: uint, allocation-percent: uint })

(define-public (register-client (name (string-ascii 128)))
  (let ((cid (var-get client-count)))
    (begin
      (map-set clients { id: cid } { name: name, manager: tx-sender, joined: burn-block-height, portfolio-value: u0 })
      (var-set client-count (+ cid u1))
      (ok cid)
    )
  )
)

(define-public (record-income (client-id uint) (amount uint))
  (match (map-get? clients { id: client-id })
    client
    (if (is-eq (get manager client) tx-sender)
      (let ((tid (var-get transaction-count)))
        (begin
          (map-set accounting-records { id: tid } { client-id: client-id, category: "income", amount: amount, date: burn-block-height })
          (var-set transaction-count (+ tid u1))
          (ok tid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (record-expense (client-id uint) (amount uint))
  (match (map-get? clients { id: client-id })
    client
    (if (is-eq (get manager client) tx-sender)
      (let ((tid (var-get transaction-count)))
        (begin
          (map-set accounting-records { id: tid } { client-id: client-id, category: "expense", amount: amount, date: burn-block-height })
          (var-set transaction-count (+ tid u1))
          (ok tid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (prepare-tax-filing (client-id uint) (year uint) (liability uint))
  (if (is-eq (var-get cfo) tx-sender)
    (begin
      (map-set tax-filings { client-id: client-id } { filing-year: year, status: "prepared", tax-liability: liability, prepared-date: burn-block-height })
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (add-investment (client-id uint) (asset-type (string-ascii 64)) (value uint) (percent uint))
  (match (map-get? clients { id: client-id })
    client
    (if (is-eq (get manager client) tx-sender)
      (let ((iid (var-get transaction-count)))
        (begin
          (map-set investment-portfolio { id: iid } { client-id: client-id, asset-type: asset-type, value: value, allocation-percent: percent })
          (var-set transaction-count (+ iid u1))
          (ok iid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-read-only (get-client (id uint))
  (map-get? clients { id: id })
)

(define-read-only (get-accounting-record (id uint))
  (map-get? accounting-records { id: id })
)

(define-read-only (get-tax-filing (client-id uint))
  (map-get? tax-filings { client-id: client-id })
)

(define-read-only (get-investment (id uint))
  (map-get? investment-portfolio { id: id })
)