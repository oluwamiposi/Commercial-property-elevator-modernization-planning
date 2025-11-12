;; Elevator Modernization Planner Contract
;; Manages elevator assessment, modernization projects, budgets, and tenant coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-insufficient-budget (err u104))
(define-constant err-project-active (err u105))

;; Data Variables
(define-data-var total-elevators uint u0)
(define-data-var total-projects uint u0)
(define-data-var total-budget uint u0)
(define-data-var next-elevator-id uint u1)
(define-data-var next-project-id uint u1)

;; Data Maps
(define-map elevators
  { elevator-id: uint }
  {
    building-id: (string-ascii 50),
    installation-year: uint,
    model-number: (string-ascii 100),
    capacity-pounds: uint,
    floors-served: uint,
    condition-score: uint,
    last-inspection: uint,
    modernization-priority: uint,
    requires-modernization: bool
  }
)

(define-map modernization-projects
  { project-id: uint }
  {
    elevator-id: uint,
    project-manager: principal,
    planned-start: uint,
    planned-completion: uint,
    actual-start: uint,
    actual-completion: uint,
    budget-allocated: uint,
    budget-spent: uint,
    status: (string-ascii 20),
    contractor: (string-ascii 200),
    scope-description: (string-ascii 500)
  }
)

(define-map tenant-schedules
  { project-id: uint }
  {
    affected-floors: (list 20 uint),
    blackout-periods: (string-ascii 200),
    alternate-elevator: uint,
    notification-sent: bool,
    disruption-level: uint
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    target-date: uint,
    completion-date: uint,
    completed: bool,
    responsible-party: (string-ascii 100)
  }
)

(define-map building-managers
  { manager: principal }
  {
    name: (string-ascii 100),
    buildings-managed: (list 10 (string-ascii 50)),
    certified: bool,
    authorization-date: uint
  }
)

;; Private Functions
(define-private (is-building-manager (caller principal))
  (match (map-get? building-managers { manager: caller })
    manager-info (get certified manager-info)
    false
  )
)

(define-private (calculate-age (installation-year uint))
  (- block-height installation-year)
)

;; Public Functions

;; Register building manager
(define-public (register-manager (manager principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len name) u0) err-invalid-input)
    
    (map-set building-managers
      { manager: manager }
      {
        name: name,
        buildings-managed: (list),
        certified: true,
        authorization-date: block-height
      }
    )
    (ok true)
  )
)

;; Register elevator
(define-public (register-elevator (building-id (string-ascii 50)) (installation-year uint) (model-number (string-ascii 100)) (capacity-pounds uint) (floors-served uint))
  (let
    (
      (elevator-id (var-get next-elevator-id))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (> capacity-pounds u0) err-invalid-input)
    (asserts! (> floors-served u0) err-invalid-input)
    
    (map-set elevators
      { elevator-id: elevator-id }
      {
        building-id: building-id,
        installation-year: installation-year,
        model-number: model-number,
        capacity-pounds: capacity-pounds,
        floors-served: floors-served,
        condition-score: u100,
        last-inspection: block-height,
        modernization-priority: u0,
        requires-modernization: false
      }
    )
    
    (var-set next-elevator-id (+ elevator-id u1))
    (var-set total-elevators (+ (var-get total-elevators) u1))
    (ok elevator-id)
  )
)

;; Update elevator condition
(define-public (update-condition (elevator-id uint) (condition-score uint) (requires-modernization bool) (priority uint))
  (let
    (
      (elevator-info (unwrap! (map-get? elevators { elevator-id: elevator-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (<= condition-score u100) err-invalid-input)
    (asserts! (<= priority u5) err-invalid-input)
    
    (map-set elevators
      { elevator-id: elevator-id }
      (merge elevator-info {
        condition-score: condition-score,
        last-inspection: block-height,
        modernization-priority: priority,
        requires-modernization: requires-modernization
      })
    )
    (ok true)
  )
)

;; Create modernization project
(define-public (create-project (elevator-id uint) (planned-start uint) (planned-completion uint) (budget-allocated uint) (contractor (string-ascii 200)) (scope-description (string-ascii 500)))
  (let
    (
      (project-id (var-get next-project-id))
      (elevator-info (unwrap! (map-get? elevators { elevator-id: elevator-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (> budget-allocated u0) err-invalid-input)
    (asserts! (> planned-completion planned-start) err-invalid-input)
    
    (map-set modernization-projects
      { project-id: project-id }
      {
        elevator-id: elevator-id,
        project-manager: tx-sender,
        planned-start: planned-start,
        planned-completion: planned-completion,
        actual-start: u0,
        actual-completion: u0,
        budget-allocated: budget-allocated,
        budget-spent: u0,
        status: "planned",
        contractor: contractor,
        scope-description: scope-description
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    (var-set total-budget (+ (var-get total-budget) budget-allocated))
    (ok project-id)
  )
)

;; Schedule tenant coordination
(define-public (schedule-tenants (project-id uint) (affected-floors (list 20 uint)) (blackout-periods (string-ascii 200)) (alternate-elevator uint) (disruption-level uint))
  (let
    (
      (project-info (unwrap! (map-get? modernization-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (<= disruption-level u5) err-invalid-input)
    
    (map-set tenant-schedules
      { project-id: project-id }
      {
        affected-floors: affected-floors,
        blackout-periods: blackout-periods,
        alternate-elevator: alternate-elevator,
        notification-sent: true,
        disruption-level: disruption-level
      }
    )
    (ok true)
  )
)

;; Start project
(define-public (start-project (project-id uint))
  (let
    (
      (project-info (unwrap! (map-get? modernization-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (is-eq (get project-manager project-info) tx-sender) err-unauthorized)
    
    (map-set modernization-projects
      { project-id: project-id }
      (merge project-info {
        actual-start: block-height,
        status: "in-progress"
      })
    )
    (ok true)
  )
)

;; Record project expense
(define-public (record-expense (project-id uint) (amount uint))
  (let
    (
      (project-info (unwrap! (map-get? modernization-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (<= (+ (get budget-spent project-info) amount) (get budget-allocated project-info)) err-insufficient-budget)
    
    (map-set modernization-projects
      { project-id: project-id }
      (merge project-info {
        budget-spent: (+ (get budget-spent project-info) amount)
      })
    )
    (ok true)
  )
)

;; Complete project
(define-public (complete-project (project-id uint))
  (let
    (
      (project-info (unwrap! (map-get? modernization-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-building-manager tx-sender) err-unauthorized)
    (asserts! (is-eq (get project-manager project-info) tx-sender) err-unauthorized)
    
    (map-set modernization-projects
      { project-id: project-id }
      (merge project-info {
        actual-completion: block-height,
        status: "completed"
      })
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-elevator-info (elevator-id uint))
  (ok (map-get? elevators { elevator-id: elevator-id }))
)

(define-read-only (get-project-info (project-id uint))
  (ok (map-get? modernization-projects { project-id: project-id }))
)

(define-read-only (get-tenant-schedule (project-id uint))
  (ok (map-get? tenant-schedules { project-id: project-id }))
)

(define-read-only (get-program-stats)
  (ok {
    total-elevators: (var-get total-elevators),
    total-projects: (var-get total-projects),
    total-budget: (var-get total-budget)
  })
)

(define-read-only (check-manager-authorization (manager principal))
  (ok (is-building-manager manager))
)
