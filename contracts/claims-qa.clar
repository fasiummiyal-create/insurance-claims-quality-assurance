(define-data-var next-audit-id uint u0)
(define-data-var next-finding-id uint u0)
(define-data-var total-files-audited uint u0)
(define-data-var compliance-score uint u85)

(define-map audits
  { audit-id: uint }
  {
    claim-file-id: (string-ascii 50),
    consultant-principal: principal,
    audit-date: uint,
    status: (string-ascii 20),
    finding-count: uint,
    quality-score: uint
  }
)

(define-map findings
  { audit-id: uint, finding-id: uint }
  {
    finding-type: (string-ascii 30),
    severity: (string-ascii 20),
    description: (string-ascii 100),
    remediation: (string-ascii 100),
    addressed: bool
  }
)

(define-map training-recommendations
  { audit-id: uint, rec-id: uint }
  {
    recommendation-text: (string-ascii 150),
    priority: uint,
    assigned-to: principal,
    completed: bool
  }
)

(define-public (create-audit (claim-file-id (string-ascii 50)))
  (let ((audit-id (var-get next-audit-id)))
    (if (> (len claim-file-id) u0)
      (begin
        (map-insert audits
          { audit-id: audit-id }
          {
            claim-file-id: claim-file-id,
            consultant-principal: tx-sender,
            audit-date: u0,
            status: "in-progress",
            finding-count: u0,
            quality-score: u50
          }
        )
        (var-set next-audit-id (+ audit-id u1))
        (var-set total-files-audited (+ (var-get total-files-audited) u1))
        (ok audit-id)
      )
      (err u1)
    )
  )
)

(define-public (add-finding (audit-id uint) (finding-type (string-ascii 30)) (severity (string-ascii 20)) (description (string-ascii 100)) (remediation (string-ascii 100)))
  (match (map-get? audits { audit-id: audit-id })
    audit (let ((finding-id (var-get next-finding-id)))
      (map-insert findings
        { audit-id: audit-id, finding-id: finding-id }
        {
          finding-type: finding-type,
          severity: severity,
          description: description,
          remediation: remediation,
          addressed: false
        }
      )
      (map-insert audits
        { audit-id: audit-id }
        (merge audit { finding-count: (+ (get finding-count audit) u1) })
      )
      (var-set next-finding-id (+ finding-id u1))
      (ok finding-id)
    )
    (err u2)
  )
)

(define-public (address-finding (audit-id uint) (finding-id uint))
  (match (map-get? findings { audit-id: audit-id, finding-id: finding-id })
    finding (begin
      (map-insert findings
        { audit-id: audit-id, finding-id: finding-id }
        (merge finding { addressed: true })
      )
      (ok true)
    )
    (err u3)
  )
)

(define-public (add-training-recommendation (audit-id uint) (recommendation (string-ascii 150)) (priority uint) (assigned-to principal))
  (match (map-get? audits { audit-id: audit-id })
    audit (if (<= priority u5)
      (let ((rec-id (var-get next-finding-id)))
        (map-insert training-recommendations
          { audit-id: audit-id, rec-id: rec-id }
          {
            recommendation-text: recommendation,
            priority: priority,
            assigned-to: assigned-to,
            completed: false
          }
        )
        (var-set next-finding-id (+ rec-id u1))
        (ok rec-id)
      )
      (err u4)
    )
    (err u2)
  )
)

(define-public (complete-training (audit-id uint) (rec-id uint))
  (match (map-get? training-recommendations { audit-id: audit-id, rec-id: rec-id })
    rec (begin
      (map-insert training-recommendations
        { audit-id: audit-id, rec-id: rec-id }
        (merge rec { completed: true })
      )
      (ok true)
    )
    (err u5)
  )
)

(define-public (finalize-audit (audit-id uint) (quality-score uint))
  (match (map-get? audits { audit-id: audit-id })
    audit (if (<= quality-score u100)
      (begin
        (map-insert audits
          { audit-id: audit-id }
          (merge audit { status: "completed", quality-score: quality-score, audit-date: u1 })
        )
        (ok true)
      )
      (err u6)
    )
    (err u2)
  )
)

(define-read-only (get-audit (audit-id uint))
  (map-get? audits { audit-id: audit-id })
)

(define-read-only (get-finding (audit-id uint) (finding-id uint))
  (map-get? findings { audit-id: audit-id, finding-id: finding-id })
)

(define-read-only (get-training-recommendation (audit-id uint) (rec-id uint))
  (map-get? training-recommendations { audit-id: audit-id, rec-id: rec-id })
)

(define-read-only (get-total-audited)
  (ok (var-get total-files-audited))
)

(define-read-only (get-compliance-score)
  (ok (var-get compliance-score))
)

