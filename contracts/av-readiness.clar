
(define-data-var contract-owner principal tx-sender)
(define-data-var assessment-active bool true)

(define-map organizations
  { org-id: uint }
  {
    principal: principal,
    org-name: (string-ascii 50),
    industry-sector: (string-ascii 30),
    current-readiness-score: uint,
    assessment-date: uint
  }
)

(define-map readiness-assessments
  { assessment-id: uint }
  {
    org-id: uint,
    infrastructure-score: uint,
    regulatory-compliance-score: uint,
    technology-maturity-score: uint,
    overall-readiness-score: uint,
    assessment-completed: bool
  }
)

(define-map pilot-programs
  { pilot-id: uint }
  {
    org-id: uint,
    pilot-name: (string-ascii 50),
    target-fleet-size: uint,
    pilot-status: (string-ascii 20),
    launch-date: uint
  }
)

(define-map regulatory-guidelines
  { guideline-id: uint }
  {
    org-id: uint,
    jurisdiction: (string-ascii 40),
    compliance-requirements: (string-ascii 100),
    approval-status: (string-ascii 15),
    last-updated: uint
  }
)

(define-map deployment-strategies
  { strategy-id: uint }
  {
    org-id: uint,
    strategy-type: (string-ascii 30),
    implementation-timeline: uint,
    expected-cost-reduction: uint,
    approved: bool
  }
)

(define-data-var next-org-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-pilot-id uint u1)
(define-data-var next-guideline-id uint u1)
(define-data-var next-strategy-id uint u1)

(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-ASSESSMENT-INACTIVE (err u101))
(define-constant ERR-ORG-NOT-FOUND (err u102))
(define-constant ERR-INVALID-SCORE (err u103))

(define-public (register-organization (org-name (string-ascii 50)) (industry-sector (string-ascii 30)))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (map-set organizations
      { org-id: (var-get next-org-id) }
      {
        principal: tx-sender,
        org-name: org-name,
        industry-sector: industry-sector,
        current-readiness-score: u0,
        assessment-date: burn-block-height
      }
    )
    (var-set next-org-id (+ (var-get next-org-id) u1))
    (ok (var-get next-org-id))
  )
)

(define-public (submit-readiness-assessment (org-id uint) (infrastructure uint) (regulatory uint) (technology uint))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (asserts! (is-some (map-get? organizations { org-id: org-id })) ERR-ORG-NOT-FOUND)
    (asserts! (and (<= infrastructure u100) (<= regulatory u100) (<= technology u100)) ERR-INVALID-SCORE)
    (let ((overall (/ (+ infrastructure (+ regulatory technology)) u3)))
      (map-set readiness-assessments
        { assessment-id: (var-get next-assessment-id) }
        {
          org-id: org-id,
          infrastructure-score: infrastructure,
          regulatory-compliance-score: regulatory,
          technology-maturity-score: technology,
          overall-readiness-score: overall,
          assessment-completed: true
        }
      )
      (let ((org (unwrap! (map-get? organizations { org-id: org-id }) ERR-ORG-NOT-FOUND)))
        (map-set organizations
          { org-id: org-id }
          {
            principal: (get principal org),
            org-name: (get org-name org),
            industry-sector: (get industry-sector org),
            current-readiness-score: overall,
            assessment-date: burn-block-height
          }
        )
      )
      (var-set next-assessment-id (+ (var-get next-assessment-id) u1))
      (ok (var-get next-assessment-id))
    )
  )
)

(define-public (create-pilot-program (org-id uint) (pilot-name (string-ascii 50)) (target-fleet-size uint))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (asserts! (is-some (map-get? organizations { org-id: org-id })) ERR-ORG-NOT-FOUND)
    (map-set pilot-programs
      { pilot-id: (var-get next-pilot-id) }
      {
        org-id: org-id,
        pilot-name: pilot-name,
        target-fleet-size: target-fleet-size,
        pilot-status: "planning",
        launch-date: u0
      }
    )
    (var-set next-pilot-id (+ (var-get next-pilot-id) u1))
    (ok (var-get next-pilot-id))
  )
)

(define-public (launch-pilot (pilot-id uint))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (let ((pilot (unwrap! (map-get? pilot-programs { pilot-id: pilot-id }) (err u104))))
      (map-set pilot-programs
        { pilot-id: pilot-id }
        {
          org-id: (get org-id pilot),
          pilot-name: (get pilot-name pilot),
          target-fleet-size: (get target-fleet-size pilot),
          pilot-status: "active",
          launch-date: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-public (add-regulatory-guidance (org-id uint) (jurisdiction (string-ascii 40)) (requirements (string-ascii 100)))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (asserts! (is-some (map-get? organizations { org-id: org-id })) ERR-ORG-NOT-FOUND)
    (map-set regulatory-guidelines
      { guideline-id: (var-get next-guideline-id) }
      {
        org-id: org-id,
        jurisdiction: jurisdiction,
        compliance-requirements: requirements,
        approval-status: "pending",
        last-updated: burn-block-height
      }
    )
    (var-set next-guideline-id (+ (var-get next-guideline-id) u1))
    (ok (var-get next-guideline-id))
  )
)

(define-public (approve-guideline (guideline-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-OWNER)
    (let ((guideline (unwrap! (map-get? regulatory-guidelines { guideline-id: guideline-id }) (err u105))))
      (map-set regulatory-guidelines
        { guideline-id: guideline-id }
        {
          org-id: (get org-id guideline),
          jurisdiction: (get jurisdiction guideline),
          compliance-requirements: (get compliance-requirements guideline),
          approval-status: "approved",
          last-updated: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-public (define-deployment-strategy (org-id uint) (strategy-type (string-ascii 30)) (timeline uint) (cost-reduction uint))
  (begin
    (asserts! (is-eq (var-get assessment-active) true) ERR-ASSESSMENT-INACTIVE)
    (asserts! (is-some (map-get? organizations { org-id: org-id })) ERR-ORG-NOT-FOUND)
    (map-set deployment-strategies
      { strategy-id: (var-get next-strategy-id) }
      {
        org-id: org-id,
        strategy-type: strategy-type,
        implementation-timeline: timeline,
        expected-cost-reduction: cost-reduction,
        approved: false
      }
    )
    (var-set next-strategy-id (+ (var-get next-strategy-id) u1))
    (ok (var-get next-strategy-id))
  )
)

(define-read-only (get-organization (org-id uint))
  (map-get? organizations { org-id: org-id })
)

(define-read-only (get-readiness-assessment (assessment-id uint))
  (map-get? readiness-assessments { assessment-id: assessment-id })
)

(define-read-only (get-pilot-program (pilot-id uint))
  (map-get? pilot-programs { pilot-id: pilot-id })
)

(define-read-only (get-regulatory-guideline (guideline-id uint))
  (map-get? regulatory-guidelines { guideline-id: guideline-id })
)

(define-read-only (get-deployment-strategy (strategy-id uint))
  (map-get? deployment-strategies { strategy-id: strategy-id })
)

