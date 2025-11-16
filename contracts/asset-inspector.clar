(define-map facilities
  { facility-id: uint }
  {
    facility-name: (string-ascii 50),
    location: (string-ascii 50),
    asset-type: (string-ascii 30),
    year-constructed: uint,
    last-inspection-date: uint,
    condition-score: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    facility-id: uint,
    inspector-principal: principal,
    condition-score: uint,
    inspection-date: uint,
    findings: (string-ascii 100),
    status: (string-ascii 15)
  }
)

(define-map lifecycle-analysis
  { analysis-id: uint }
  {
    facility-id: uint,
    current-age: uint,
    expected-lifespan: uint,
    remaining-life: uint,
    maintenance-cost: uint,
    replacement-cost: uint,
    next-review-date: uint
  }
)

(define-map capital-plans
  { plan-id: uint }
  {
    facility-id: uint,
    priority-level: uint,
    estimated-cost: uint,
    planning-year: uint,
    work-type: (string-ascii 30),
    status: (string-ascii 15)
  }
)

(define-data-var total-facilities uint u0)
(define-data-var total-inspections uint u0)
(define-data-var total-lifecycle-analyses uint u0)
(define-data-var total-capital-plans uint u0)

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_FACILITY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SCORE (err u102))
(define-constant ERR_INSPECTION_NOT_FOUND (err u103))
(define-constant ERR_INVALID_COST (err u104))

(define-public (register-facility
  (facility-id uint)
  (name (string-ascii 50))
  (location (string-ascii 50))
  (asset-type (string-ascii 30))
  (year-constructed uint)
)
  (begin
    (map-set facilities
      { facility-id: facility-id }
      {
        facility-name: name,
        location: location,
        asset-type: asset-type,
        year-constructed: year-constructed,
        last-inspection-date: u0,
        condition-score: u0
      }
    )
    (var-set total-facilities (+ (var-get total-facilities) u1))
    (ok facility-id)
  )
)

(define-public (record-inspection
  (inspection-id uint)
  (facility-id uint)
  (condition-score uint)
  (findings (string-ascii 100))
)
  (if (and (is-some (map-get? facilities { facility-id: facility-id })) (<= condition-score u100))
    (let ((facility (unwrap-panic (map-get? facilities { facility-id: facility-id }))))
      (map-set inspections
        { inspection-id: inspection-id }
        {
          facility-id: facility-id,
          inspector-principal: tx-sender,
          condition-score: condition-score,
          inspection-date: u0,
          findings: findings,
          status: "completed"
        }
      )
      (map-set facilities
        { facility-id: facility-id }
        (merge facility {
          condition-score: condition-score,
          last-inspection-date: u0
        })
      )
      (var-set total-inspections (+ (var-get total-inspections) u1))
      (ok inspection-id)
    )
    (if (is-none (map-get? facilities { facility-id: facility-id }))
      ERR_FACILITY_NOT_FOUND
      ERR_INVALID_SCORE
    )
  )
)

(define-public (analyze-lifecycle
  (analysis-id uint)
  (facility-id uint)
  (current-age uint)
  (expected-lifespan uint)
  (maintenance-cost uint)
  (replacement-cost uint)
)
  (if (is-some (map-get? facilities { facility-id: facility-id }))
    (let ((remaining (if (>= expected-lifespan current-age) (- expected-lifespan current-age) u0)))
      (map-set lifecycle-analysis
        { analysis-id: analysis-id }
        {
          facility-id: facility-id,
          current-age: current-age,
          expected-lifespan: expected-lifespan,
          remaining-life: remaining,
          maintenance-cost: maintenance-cost,
          replacement-cost: replacement-cost,
          next-review-date: u0
        }
      )
      (var-set total-lifecycle-analyses (+ (var-get total-lifecycle-analyses) u1))
      (ok analysis-id)
    )
    ERR_FACILITY_NOT_FOUND
  )
)

(define-public (create-capital-plan
  (plan-id uint)
  (facility-id uint)
  (priority-level uint)
  (estimated-cost uint)
  (planning-year uint)
  (work-type (string-ascii 30))
)
  (if (and (is-some (map-get? facilities { facility-id: facility-id })) (> estimated-cost u0))
    (begin
      (map-set capital-plans
        { plan-id: plan-id }
        {
          facility-id: facility-id,
          priority-level: priority-level,
          estimated-cost: estimated-cost,
          planning-year: planning-year,
          work-type: work-type,
          status: "planned"
        }
      )
      (var-set total-capital-plans (+ (var-get total-capital-plans) u1))
      (ok plan-id)
    )
    (if (is-none (map-get? facilities { facility-id: facility-id }))
      ERR_FACILITY_NOT_FOUND
      ERR_INVALID_COST
    )
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-lifecycle-analysis (analysis-id uint))
  (map-get? lifecycle-analysis { analysis-id: analysis-id })
)

(define-read-only (get-capital-plan (plan-id uint))
  (map-get? capital-plans { plan-id: plan-id })
)

(define-read-only (get-total-facilities)
  (var-get total-facilities)
)

(define-read-only (get-total-inspections)
  (var-get total-inspections)
)

(define-read-only (get-total-lifecycle-analyses)
  (var-get total-lifecycle-analyses)
)

(define-read-only (get-total-capital-plans)
  (var-get total-capital-plans)
)

