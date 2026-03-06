;; title: scope-creep-amplifier
;; version: 1.0.0
;; summary: Exponentially expands simple tasks into month-long odysseys
;; description: A smart contract that tracks and amplifies scope creep in software projects

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-task-not-found (err u101))
(define-constant err-invalid-complexity (err u102))
(define-constant err-task-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))

;; Task status types
(define-constant status-simple u1)
(define-constant status-moderate u2)
(define-constant status-complex u3)
(define-constant status-odyssey u4)
(define-constant status-existential u5)

;; Complexity multipliers
(define-constant multiplier-base u2)
(define-constant multiplier-moderate u5)
(define-constant multiplier-complex u10)
(define-constant multiplier-odyssey u50)
(define-constant multiplier-existential u100)

;; Data Variables
(define-data-var task-counter uint u0)
(define-data-var total-scope-creep uint u0)
(define-data-var global-amplification-factor uint u1)

;; Data Maps
(define-map tasks
  { task-id: uint }
  {
    creator: principal,
    original-description: (string-ascii 256),
    current-description: (string-ascii 256),
    initial-complexity: uint,
    current-complexity: uint,
    status: uint,
    created-at: uint,
    expansion-count: uint,
    is-completed: bool
  }
)

(define-map user-task-stats
  { user: principal }
  {
    total-tasks: uint,
    completed-tasks: uint,
    total-expansions: uint,
    max-expansion-multiplier: uint
  }
)

(define-map task-expansion-history
  { task-id: uint, expansion-num: uint }
  {
    previous-complexity: uint,
    new-complexity: uint,
    expansion-reason: (string-ascii 128),
    timestamp: uint
  }
)

;; Private Functions
(define-private (calculate-expansion-multiplier (current-status uint))
  (if (is-eq current-status status-simple)
    multiplier-base
    (if (is-eq current-status status-moderate)
      multiplier-moderate
      (if (is-eq current-status status-complex)
        multiplier-complex
        (if (is-eq current-status status-odyssey)
          multiplier-odyssey
          multiplier-existential
        )
      )
    )
  )
)

(define-private (update-user-stats (user principal) (expansion-multiplier uint))
  (let
    (
      (current-stats (default-to
        { total-tasks: u0, completed-tasks: u0, total-expansions: u0, max-expansion-multiplier: u0 }
        (map-get? user-task-stats { user: user })
      ))
    )
    (map-set user-task-stats
      { user: user }
      {
        total-tasks: (get total-tasks current-stats),
        completed-tasks: (get completed-tasks current-stats),
        total-expansions: (+ (get total-expansions current-stats) u1),
        max-expansion-multiplier: (if (> expansion-multiplier (get max-expansion-multiplier current-stats))
          expansion-multiplier
          (get max-expansion-multiplier current-stats)
        )
      }
    )
  )
)

;; Public Functions
(define-public (create-task (description (string-ascii 256)) (initial-complexity uint))
  (let
    (
      (new-task-id (+ (var-get task-counter) u1))
      (current-stats (default-to
        { total-tasks: u0, completed-tasks: u0, total-expansions: u0, max-expansion-multiplier: u0 }
        (map-get? user-task-stats { user: tx-sender })
      ))
    )
    (asserts! (and (>= initial-complexity u1) (<= initial-complexity u100)) err-invalid-complexity)
    (map-set tasks
      { task-id: new-task-id }
      {
        creator: tx-sender,
        original-description: description,
        current-description: description,
        initial-complexity: initial-complexity,
        current-complexity: initial-complexity,
        status: status-simple,
        created-at: stacks-block-height,
        expansion-count: u0,
        is-completed: false
      }
    )
    (map-set user-task-stats
      { user: tx-sender }
      (merge current-stats { total-tasks: (+ (get total-tasks current-stats) u1) })
    )
    (var-set task-counter new-task-id)
    (ok new-task-id)
  )
)

(define-public (amplify-scope (task-id uint) (new-description (string-ascii 256)) (reason (string-ascii 128)))
  (let
    (
      (task (unwrap! (map-get? tasks { task-id: task-id }) err-task-not-found))
      (expansion-num (+ (get expansion-count task) u1))
      (multiplier (calculate-expansion-multiplier (get status task)))
      (new-complexity (* (get current-complexity task) multiplier))
      (new-status (if (>= new-complexity u1000)
        status-existential
        (if (>= new-complexity u500)
          status-odyssey
          (if (>= new-complexity u100)
            status-complex
            (if (>= new-complexity u20)
              status-moderate
              status-simple
            )
          )
        )
      ))
    )
    (asserts! (is-eq (get creator task) tx-sender) err-unauthorized)
    (asserts! (not (get is-completed task)) err-invalid-status)
    
    (map-set tasks
      { task-id: task-id }
      (merge task {
        current-description: new-description,
        current-complexity: new-complexity,
        status: new-status,
        expansion-count: expansion-num
      })
    )
    
    (map-set task-expansion-history
      { task-id: task-id, expansion-num: expansion-num }
      {
        previous-complexity: (get current-complexity task),
        new-complexity: new-complexity,
        expansion-reason: reason,
        timestamp: stacks-block-height
      }
    )
    
    (update-user-stats tx-sender multiplier)
    (var-set total-scope-creep (+ (var-get total-scope-creep) (- new-complexity (get current-complexity task))))
    
    (ok { new-complexity: new-complexity, new-status: new-status, multiplier: multiplier })
  )
)

(define-public (complete-task (task-id uint))
  (let
    (
      (task (unwrap! (map-get? tasks { task-id: task-id }) err-task-not-found))
      (user-stats (unwrap! (map-get? user-task-stats { user: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get creator task) tx-sender) err-unauthorized)
    (asserts! (not (get is-completed task)) err-invalid-status)
    
    (map-set tasks
      { task-id: task-id }
      (merge task { is-completed: true })
    )
    
    (map-set user-task-stats
      { user: tx-sender }
      (merge user-stats { completed-tasks: (+ (get completed-tasks user-stats) u1) })
    )
    
    (ok true)
  )
)

(define-public (set-global-amplification (new-factor uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set global-amplification-factor new-factor)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-task (task-id uint))
  (ok (map-get? tasks { task-id: task-id }))
)

(define-read-only (get-task-expansion (task-id uint) (expansion-num uint))
  (ok (map-get? task-expansion-history { task-id: task-id, expansion-num: expansion-num }))
)

(define-read-only (get-user-stats (user principal))
  (ok (map-get? user-task-stats { user: user }))
)

(define-read-only (get-total-scope-creep)
  (ok (var-get total-scope-creep))
)

(define-read-only (get-task-counter)
  (ok (var-get task-counter))
)

(define-read-only (calculate-expansion-factor (task-id uint))
  (let
    (
      (task (unwrap! (map-get? tasks { task-id: task-id }) err-task-not-found))
    )
    (ok (/ (* (get current-complexity task) u100) (get initial-complexity task)))
  )
)

(define-read-only (get-amplification-factor)
  (ok (var-get global-amplification-factor))
)

