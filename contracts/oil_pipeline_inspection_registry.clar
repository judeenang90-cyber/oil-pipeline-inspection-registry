;; title: oil_pipeline_inspection_registry
;; version: 1.0.0
;; summary: Smart contract for Oil Pipeline Inspection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-inspection-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map pipelines
  { pipeline-id: (string-ascii 50) }
  { owner: principal, location: (string-ascii 100), status: (string-ascii 20), created-at: uint }
)

(define-map inspections
  { inspection-id: uint }
  { pipeline-id: (string-ascii 50), inspector: principal, condition: (string-ascii 50), severity: uint, timestamp: uint }
)

(define-map inspection-history
  { pipeline-id: (string-ascii 50) }
  { last-inspection: uint, total-inspections: uint }
)

(define-public (register-pipeline (pipeline-id (string-ascii 50)) (location (string-ascii 100)))
  (let ((existing (map-get? pipelines { pipeline-id: pipeline-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (ok (map-set pipelines
        { pipeline-id: pipeline-id }
        { owner: tx-sender, location: location, status: "active", created-at: burn-block-height }
      ))
    )
  )
)

(define-public (submit-inspection (pipeline-id (string-ascii 50)) (condition (string-ascii 50)) (severity uint))
  (let (
    (pipeline (map-get? pipelines { pipeline-id: pipeline-id }))
    (current-id (var-get next-inspection-id))
  )
    (if (is-none pipeline)
      (err ERR-NOT-FOUND)
      (if (> severity u10)
        (err ERR-INVALID-INPUT)
        (begin
          (map-set inspections
            { inspection-id: current-id }
            { pipeline-id: pipeline-id, inspector: tx-sender, condition: condition, severity: severity, timestamp: burn-block-height }
          )
          (let ((history (map-get? inspection-history { pipeline-id: pipeline-id })))
            (if (is-some history)
              (map-set inspection-history
                { pipeline-id: pipeline-id }
                { last-inspection: current-id, total-inspections: (+ (get total-inspections (unwrap! history (err ERR-NOT-FOUND))) u1) }
              )
              (map-set inspection-history
                { pipeline-id: pipeline-id }
                { last-inspection: current-id, total-inspections: u1 }
              )
            )
          )
          (var-set next-inspection-id (+ current-id u1))
          (ok current-id)
        )
      )
    )
  )
)

(define-public (update-pipeline-status (pipeline-id (string-ascii 50)) (new-status (string-ascii 20)))
  (let ((pipeline (map-get? pipelines { pipeline-id: pipeline-id })))
    (if (is-none pipeline)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap! pipeline (err ERR-NOT-FOUND)))))
        (err ERR-UNAUTHORIZED)
        (ok (map-set pipelines
          { pipeline-id: pipeline-id }
          (merge (unwrap! pipeline (err ERR-NOT-FOUND)) { status: new-status })
        ))
      )
    )
  )
)

(define-read-only (get-pipeline-info (pipeline-id (string-ascii 50)))
  (map-get? pipelines { pipeline-id: pipeline-id })
)

(define-read-only (get-inspection-details (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-pipeline-history (pipeline-id (string-ascii 50)))
  (map-get? inspection-history { pipeline-id: pipeline-id })
)

(define-read-only (get-next-inspection-id)
  (var-get next-inspection-id)
)
