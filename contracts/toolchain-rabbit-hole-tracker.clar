;; title: toolchain-rabbit-hole-tracker
;; version: 1.0.0
;; summary: Maps the journey from 'update CSS' to 'learning Rust'
;; description: Tracks developer journeys through toolchain rabbit holes and technology pivots

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-journey-not-found (err u201))
(define-constant err-invalid-depth (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-journey-exists (err u204))
(define-constant err-step-not-found (err u205))
(define-constant err-invalid-pivot (err u206))

;; Rabbit hole depth levels
(define-constant depth-surface u1)
(define-constant depth-shallow u2)
(define-constant depth-medium u3)
(define-constant depth-deep u4)
(define-constant depth-abyss u5)

;; Technology category types
(define-constant tech-frontend u1)
(define-constant tech-backend u2)
(define-constant tech-systems u3)
(define-constant tech-tooling u4)
(define-constant tech-language u5)

;; Data Variables
(define-data-var journey-counter uint u0)
(define-data-var total-rabbit-holes uint u0)
(define-data-var deepest-hole-depth uint u0)
(define-data-var total-technology-pivots uint u0)

;; Data Maps
(define-map journeys
  { journey-id: uint }
  {
    developer: principal,
    original-task: (string-ascii 256),
    current-focus: (string-ascii 256),
    start-technology: (string-ascii 64),
    current-technology: (string-ascii 64),
    depth-level: uint,
    step-count: uint,
    pivot-count: uint,
    started-at: uint,
    is-active: bool,
    total-time-spent: uint
  }
)

(define-map journey-steps
  { journey-id: uint, step-num: uint }
  {
    from-tech: (string-ascii 64),
    to-tech: (string-ascii 64),
    reason: (string-ascii 256),
    tech-category: uint,
    depth-change: int,
    timestamp: uint
  }
)

(define-map developer-stats
  { developer: principal }
  {
    total-journeys: uint,
    completed-journeys: uint,
    total-pivots: uint,
    max-depth-reached: uint,
    total-steps: uint,
    most-visited-category: uint
  }
)

(define-map technology-popularity
  { tech-name: (string-ascii 64) }
  {
    visit-count: uint,
    pivot-from-count: uint,
    pivot-to-count: uint,
    average-depth: uint
  }
)

;; Private Functions
(define-private (calculate-depth-level (step-count uint) (pivot-count uint))
  (let
    (
      (combined-score (+ step-count (* pivot-count u2)))
    )
    (if (>= combined-score u50)
      depth-abyss
      (if (>= combined-score u30)
        depth-deep
        (if (>= combined-score u15)
          depth-medium
          (if (>= combined-score u5)
            depth-shallow
            depth-surface
          )
        )
      )
    )
  )
)

(define-private (update-developer-stats (developer principal) (new-pivot bool) (depth uint))
  (let
    (
      (current-stats (default-to
        { total-journeys: u0, completed-journeys: u0, total-pivots: u0, max-depth-reached: u0, total-steps: u0, most-visited-category: u0 }
        (map-get? developer-stats { developer: developer })
      ))
    )
    (map-set developer-stats
      { developer: developer }
      {
        total-journeys: (get total-journeys current-stats),
        completed-journeys: (get completed-journeys current-stats),
        total-pivots: (if new-pivot (+ (get total-pivots current-stats) u1) (get total-pivots current-stats)),
        max-depth-reached: (if (> depth (get max-depth-reached current-stats)) depth (get max-depth-reached current-stats)),
        total-steps: (+ (get total-steps current-stats) u1),
        most-visited-category: (get most-visited-category current-stats)
      }
    )
  )
)

(define-private (update-tech-popularity (tech (string-ascii 64)) (is-pivot-from bool) (is-pivot-to bool) (depth uint))
  (let
    (
      (current-stats (default-to
        { visit-count: u0, pivot-from-count: u0, pivot-to-count: u0, average-depth: u0 }
        (map-get? technology-popularity { tech-name: tech })
      ))
      (new-visit-count (+ (get visit-count current-stats) u1))
    )
    (map-set technology-popularity
      { tech-name: tech }
      {
        visit-count: new-visit-count,
        pivot-from-count: (if is-pivot-from (+ (get pivot-from-count current-stats) u1) (get pivot-from-count current-stats)),
        pivot-to-count: (if is-pivot-to (+ (get pivot-to-count current-stats) u1) (get pivot-to-count current-stats)),
        average-depth: (/ (+ (* (get average-depth current-stats) (get visit-count current-stats)) depth) new-visit-count)
      }
    )
  )
)

;; Public Functions
(define-public (start-journey (original-task (string-ascii 256)) (start-tech (string-ascii 64)))
  (let
    (
      (new-journey-id (+ (var-get journey-counter) u1))
      (dev-stats (default-to
        { total-journeys: u0, completed-journeys: u0, total-pivots: u0, max-depth-reached: u0, total-steps: u0, most-visited-category: u0 }
        (map-get? developer-stats { developer: tx-sender })
      ))
    )
    (map-set journeys
      { journey-id: new-journey-id }
      {
        developer: tx-sender,
        original-task: original-task,
        current-focus: original-task,
        start-technology: start-tech,
        current-technology: start-tech,
        depth-level: depth-surface,
        step-count: u0,
        pivot-count: u0,
        started-at: stacks-block-height,
        is-active: true,
        total-time-spent: u0
      }
    )
    
    (map-set developer-stats
      { developer: tx-sender }
      (merge dev-stats { total-journeys: (+ (get total-journeys dev-stats) u1) })
    )
    
    (update-tech-popularity start-tech false false depth-surface)
    (var-set journey-counter new-journey-id)
    (var-set total-rabbit-holes (+ (var-get total-rabbit-holes) u1))
    
    (ok new-journey-id)
  )
)

(define-public (add-pivot (journey-id uint) (new-tech (string-ascii 64)) (reason (string-ascii 256)) (tech-category uint))
  (let
    (
      (journey (unwrap! (map-get? journeys { journey-id: journey-id }) err-journey-not-found))
      (new-step-num (+ (get step-count journey) u1))
      (new-pivot-count (+ (get pivot-count journey) u1))
      (new-depth (calculate-depth-level new-step-num new-pivot-count))
    )
    (asserts! (is-eq (get developer journey) tx-sender) err-unauthorized)
    (asserts! (get is-active journey) err-invalid-pivot)
    (asserts! (and (>= tech-category tech-frontend) (<= tech-category tech-language)) err-invalid-pivot)
    
    (map-set journey-steps
      { journey-id: journey-id, step-num: new-step-num }
      {
        from-tech: (get current-technology journey),
        to-tech: new-tech,
        reason: reason,
        tech-category: tech-category,
        depth-change: (to-int (- new-depth (get depth-level journey))),
        timestamp: stacks-block-height
      }
    )
    
    (map-set journeys
      { journey-id: journey-id }
      (merge journey {
        current-technology: new-tech,
        depth-level: new-depth,
        step-count: new-step-num,
        pivot-count: new-pivot-count
      })
    )
    
    (update-developer-stats tx-sender true new-depth)
    (update-tech-popularity (get current-technology journey) true false new-depth)
    (update-tech-popularity new-tech false true new-depth)
    
    (if (> new-depth (var-get deepest-hole-depth))
      (var-set deepest-hole-depth new-depth)
      true
    )
    
    (var-set total-technology-pivots (+ (var-get total-technology-pivots) u1))
    
    (ok { new-depth: new-depth, step-num: new-step-num, pivot-count: new-pivot-count })
  )
)

(define-public (add-step (journey-id uint) (new-focus (string-ascii 256)))
  (let
    (
      (journey (unwrap! (map-get? journeys { journey-id: journey-id }) err-journey-not-found))
      (new-step-num (+ (get step-count journey) u1))
      (new-depth (calculate-depth-level new-step-num (get pivot-count journey)))
    )
    (asserts! (is-eq (get developer journey) tx-sender) err-unauthorized)
    (asserts! (get is-active journey) err-invalid-pivot)
    
    (map-set journeys
      { journey-id: journey-id }
      (merge journey {
        current-focus: new-focus,
        step-count: new-step-num,
        depth-level: new-depth
      })
    )
    
    (update-developer-stats tx-sender false new-depth)
    
    (ok { new-step-num: new-step-num, new-depth: new-depth })
  )
)

(define-public (complete-journey (journey-id uint) (time-spent uint))
  (let
    (
      (journey (unwrap! (map-get? journeys { journey-id: journey-id }) err-journey-not-found))
      (dev-stats (unwrap! (map-get? developer-stats { developer: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get developer journey) tx-sender) err-unauthorized)
    (asserts! (get is-active journey) err-invalid-pivot)
    
    (map-set journeys
      { journey-id: journey-id }
      (merge journey { is-active: false, total-time-spent: time-spent })
    )
    
    (map-set developer-stats
      { developer: tx-sender }
      (merge dev-stats { completed-journeys: (+ (get completed-journeys dev-stats) u1) })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-journey (journey-id uint))
  (ok (map-get? journeys { journey-id: journey-id }))
)

(define-read-only (get-journey-step (journey-id uint) (step-num uint))
  (ok (map-get? journey-steps { journey-id: journey-id, step-num: step-num }))
)

(define-read-only (get-developer-stats (developer principal))
  (ok (map-get? developer-stats { developer: developer }))
)

(define-read-only (get-tech-popularity (tech-name (string-ascii 64)))
  (ok (map-get? technology-popularity { tech-name: tech-name }))
)

(define-read-only (get-global-stats)
  (ok {
    total-journeys: (var-get journey-counter),
    total-rabbit-holes: (var-get total-rabbit-holes),
    deepest-depth: (var-get deepest-hole-depth),
    total-pivots: (var-get total-technology-pivots)
  })
)

(define-read-only (calculate-rabbit-hole-score (journey-id uint))
  (let
    (
      (journey (unwrap! (map-get? journeys { journey-id: journey-id }) err-journey-not-found))
    )
    (ok (* (get step-count journey) (+ (get pivot-count journey) u1) (get depth-level journey)))
  )
)

(define-read-only (get-journey-counter)
  (ok (var-get journey-counter))
)

