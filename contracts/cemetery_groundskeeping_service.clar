;; title: cemetery_groundskeeping_service
;; version: 1.0.0
;; summary: Smart contract for Cemetery Groundskeeping Service

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-SCHEDULED u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var service-fee uint u50000)

(define-map plots
  { plot-id: uint }
  { owner: principal, location: (string-ascii 100), last-maintained: uint, status: (string-ascii 20) }
)

(define-map maintenance-jobs
  { job-id: uint }
  { plot-id: uint, service-type: (string-ascii 50), scheduled-date: uint, completed: bool, cost: uint }
)

(define-map job-counter
  { counter: (string-ascii 10) }
  { value: uint }
)

(define-map plot-counter
  { counter: (string-ascii 10) }
  { value: uint }
)

(define-private (get-next-job-id)
  (let ((current (default-to { value: u0 } (map-get? job-counter { counter: "jobs" }))))
    (map-set job-counter { counter: "jobs" } { value: (+ (get value current) u1) })
    (get value current)
  )
)

(define-private (get-next-plot-id)
  (let ((current (default-to { value: u0 } (map-get? plot-counter { counter: "plots" }))))
    (map-set plot-counter { counter: "plots" } { value: (+ (get value current) u1) })
    (get value current)
  )
)

(define-public (register-plot (owner principal) (location (string-ascii 100)))
  (let ((plot-id (get-next-plot-id)))
    (map-set plots
      { plot-id: plot-id }
      { owner: owner, location: location, last-maintained: burn-block-height, status: "active" }
    )
    (ok plot-id)
  )
)

(define-public (schedule-maintenance (plot-id uint) (service-type (string-ascii 50)) (scheduled-date uint))
  (let ((plot (map-get? plots { plot-id: plot-id })))
    (if (is-none plot)
      (err ERR-NOT-FOUND)
      (let ((job-id (get-next-job-id)))
        (map-set maintenance-jobs
          { job-id: job-id }
          { plot-id: plot-id, service-type: service-type, scheduled-date: scheduled-date, completed: false, cost: (var-get service-fee) }
        )
        (ok job-id)
      )
    )
  )
)

(define-public (complete-maintenance (job-id uint))
  (let ((job (map-get? maintenance-jobs { job-id: job-id })))
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (let ((job-data (unwrap-panic job))
            (plot-id (get plot-id job-data)))
        (map-set maintenance-jobs
          { job-id: job-id }
          (merge job-data { completed: true })
        )
        (map-set plots
          { plot-id: plot-id }
          (merge (unwrap-panic (map-get? plots { plot-id: plot-id })) { last-maintained: burn-block-height })
        )
        (ok true)
      )
    )
  )
)

(define-public (update-plot-status (plot-id uint) (new-status (string-ascii 20)))
  (let ((plot (map-get? plots { plot-id: plot-id })))
    (if (is-none plot)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set plots
            { plot-id: plot-id }
            (merge (unwrap-panic plot) { status: new-status })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (set-service-fee (new-fee uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set service-fee new-fee)
      (ok true)
    )
  )
)

(define-read-only (get-plot (plot-id uint))
  (map-get? plots { plot-id: plot-id })
)

(define-read-only (get-job (job-id uint))
  (map-get? maintenance-jobs { job-id: job-id })
)

(define-read-only (get-current-service-fee)
  (ok (var-get service-fee))
)
