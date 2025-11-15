(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID (err u103))

(define-data-var admin principal tx-sender)
(define-data-var project-count uint u0)
(define-data-var credit-counter uint u0)

(define-map projects { id: uint } { owner: principal, name: (string-ascii 128), status: (string-ascii 32), created: uint })
(define-map credit-applications { id: uint } { project-id: uint, amount: uint, eligibility-score: uint, approved: bool })
(define-map compliance-tracking { project-id: uint } { verified: bool, last-check: uint, documentation-complete: bool })
(define-map monetization-records { id: uint } { project-id: uint, monetized-amount: uint, buyer: principal, transaction-date: uint })

(define-public (register-project (name (string-ascii 128)))
  (let ((pid (var-get project-count)))
    (begin
      (map-set projects { id: pid } { owner: tx-sender, name: name, status: "pending", created: burn-block-height })
      (var-set project-count (+ pid u1))
      (ok pid)
    )
  )
)

(define-public (apply-for-credit (project-id uint) (amount uint))
  (match (map-get? projects { id: project-id })
    project
    (if (is-eq (get owner project) tx-sender)
      (let ((cid (var-get credit-counter)))
        (begin
          (map-set credit-applications { id: cid } { project-id: project-id, amount: amount, eligibility-score: u0, approved: false })
          (var-set credit-counter (+ cid u1))
          (ok cid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (verify-compliance (project-id uint) (complete bool))
  (if (is-eq (var-get admin) tx-sender)
    (begin
      (map-set compliance-tracking { project-id: project-id } { verified: true, last-check: burn-block-height, documentation-complete: complete })
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (approve-credit (app-id uint) (score uint))
  (if (is-eq (var-get admin) tx-sender)
    (match (map-get? credit-applications { id: app-id })
      app
      (begin
        (map-set credit-applications { id: app-id } (merge app { eligibility-score: score, approved: true }))
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (monetize-credit (project-id uint) (amount uint) (buyer principal))
  (match (map-get? projects { id: project-id })
    project
    (if (is-eq (get owner project) tx-sender)
      (let ((mid (var-get credit-counter)))
        (begin
          (map-set monetization-records { id: mid } { project-id: project-id, monetized-amount: amount, buyer: buyer, transaction-date: burn-block-height })
          (var-set credit-counter (+ mid u1))
          (ok mid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-read-only (get-project (id uint))
  (map-get? projects { id: id })
)

(define-read-only (get-credit-application (id uint))
  (map-get? credit-applications { id: id })
)

(define-read-only (get-compliance (project-id uint))
  (map-get? compliance-tracking { project-id: project-id })
)

(define-read-only (get-monetization (id uint))
  (map-get? monetization-records { id: id })
)