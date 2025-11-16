
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-OWNER (err u1001))
(define-constant ERR-NOT-FOUND (err u1002))
(define-constant ERR-INVALID-GRANT (err u1003))
(define-constant ERR-INSUFFICIENT-FUNDS (err u1004))

(define-map grant-opportunities
  { opportunity-id: uint }
  {
    funder-name: (string-ascii 64),
    program-name: (string-ascii 64),
    funding-amount: uint,
    deadline: uint,
    eligibility-desc: (string-ascii 256),
    posted-date: uint,
    active: bool
  }
)

(define-map grant-applications
  { application-id: uint }
  {
    opportunity-id: uint,
    agency-name: (string-ascii 64),
    application-status: (string-ascii 16),
    submitted-date: uint,
    award-amount: uint,
    project-description: (string-ascii 256)
  }
)

(define-map awarded-grants
  { award-id: uint }
  {
    application-id: uint,
    agency-name: (string-ascii 64),
    award-date: uint,
    amount-awarded: uint,
    first-milestone-date: uint,
    final-report-date: uint
  }
)

(define-map grant-reports
  { report-id: uint }
  {
    award-id: uint,
    milestone-number: uint,
    completion-status: (string-ascii 16),
    funds-utilized: uint,
    report-date: uint,
    progress-summary: (string-ascii 256)
  }
)

(define-data-var next-opportunity-id uint u0)
(define-data-var next-application-id uint u0)
(define-data-var next-award-id uint u0)
(define-data-var next-report-id uint u0)
(define-data-var total-grants-awarded uint u0)
(define-data-var total-agencies-funded uint u0)

(define-public (post-grant-opportunity (funder (string-ascii 64)) (program (string-ascii 64)) (amount uint) (deadline uint) (eligibility (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    
    (let ((opportunity-id (var-get next-opportunity-id)))
      (map-set grant-opportunities
        { opportunity-id: opportunity-id }
        {
          funder-name: funder,
          program-name: program,
          funding-amount: amount,
          deadline: deadline,
          eligibility-desc: eligibility,
          posted-date: burn-block-height,
          active: true
        }
      )
      (var-set next-opportunity-id (+ opportunity-id u1))
      (ok opportunity-id)
    )
  )
)

(define-public (submit-grant-application (opportunity-id uint) (agency (string-ascii 64)) (description (string-ascii 256)) (requested-amount uint))
  (begin
    (asserts! (is-some (map-get? grant-opportunities { opportunity-id: opportunity-id })) ERR-NOT-FOUND)
    
    (let (
      (opportunity (unwrap! (map-get? grant-opportunities { opportunity-id: opportunity-id }) ERR-NOT-FOUND))
      (application-id (var-get next-application-id))
    )
      (asserts! (<= requested-amount (get funding-amount opportunity)) ERR-INVALID-GRANT)
      
      (map-set grant-applications
        { application-id: application-id }
        {
          opportunity-id: opportunity-id,
          agency-name: agency,
          application-status: "submitted",
          submitted-date: burn-block-height,
          award-amount: u0,
          project-description: description
        }
      )
      (var-set next-application-id (+ application-id u1))
      (ok application-id)
    )
  )
)

(define-public (award-grant (application-id uint) (award-amount uint) (first-milestone uint) (final-date uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? grant-applications { application-id: application-id })) ERR-NOT-FOUND)
    
    (let (
      (application (unwrap! (map-get? grant-applications { application-id: application-id }) ERR-NOT-FOUND))
      (award-id (var-get next-award-id))
    )
      (map-set awarded-grants
        { award-id: award-id }
        {
          application-id: application-id,
          agency-name: (get agency-name application),
          award-date: burn-block-height,
          amount-awarded: award-amount,
          first-milestone-date: first-milestone,
          final-report-date: final-date
        }
      )
      
      (map-set grant-applications
        { application-id: application-id }
        (merge application
          {
            application-status: "awarded  ",
            award-amount: award-amount
          }
        )
      )
      
      (var-set next-award-id (+ award-id u1))
      (var-set total-grants-awarded (+ (var-get total-grants-awarded) award-amount))
      (var-set total-agencies-funded (+ (var-get total-agencies-funded) u1))
      (ok award-id)
    )
  )
)

(define-public (submit-milestone-report (award-id uint) (milestone uint) (utilized uint) (status (string-ascii 16)) (summary (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? awarded-grants { award-id: award-id })) ERR-NOT-FOUND)
    
    (let (
      (award (unwrap! (map-get? awarded-grants { award-id: award-id }) ERR-NOT-FOUND))
      (report-id (var-get next-report-id))
    )
      (asserts! (<= utilized (get amount-awarded award)) ERR-INSUFFICIENT-FUNDS)
      
      (map-set grant-reports
        { report-id: report-id }
        {
          award-id: award-id,
          milestone-number: milestone,
          completion-status: status,
          funds-utilized: utilized,
          report-date: burn-block-height,
          progress-summary: summary
        }
      )
      (var-set next-report-id (+ report-id u1))
      (ok report-id)
    )
  )
)

(define-read-only (get-opportunity (opportunity-id uint))
  (map-get? grant-opportunities { opportunity-id: opportunity-id })
)

(define-read-only (get-application (application-id uint))
  (map-get? grant-applications { application-id: application-id })
)

(define-read-only (get-award (award-id uint))
  (map-get? awarded-grants { award-id: award-id })
)

(define-read-only (get-report (report-id uint))
  (map-get? grant-reports { report-id: report-id })
)

(define-read-only (get-total-awarded)
  (var-get total-grants-awarded)
)

(define-read-only (get-total-agencies)
  (var-get total-agencies-funded)
)

