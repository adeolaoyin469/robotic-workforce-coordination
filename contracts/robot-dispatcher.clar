;; title: robot-dispatcher
;; version: 1.0.0
;; summary: Decentralized platform coordinating robotic services across industries
;; description: Match robotic services with customer needs, coordinate multi-robot tasks, manage automatic payments for robotic work, track robot performance and maintenance, and ensure task completion verification

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ROBOT_NOT_FOUND (err u101))
(define-constant ERR_TASK_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u103))
(define-constant ERR_INVALID_STATUS (err u104))
(define-constant ERR_ROBOT_UNAVAILABLE (err u105))
(define-constant ERR_TASK_COMPLETED (err u106))
(define-constant ERR_INVALID_RATING (err u107))

(define-constant PLATFORM_FEE_PERCENT u10)
(define-constant MIN_TASK_PAYMENT u50)
(define-constant MAX_ROBOTS_PER_TASK u10)
(define-constant REPUTATION_THRESHOLD u80)
(define-constant TASK_TIMEOUT_BLOCKS u1440) ;; ~24 hours

;; data vars
(define-data-var total-robots uint u0)
(define-data-var total-tasks uint u0)
(define-data-var total-completed-tasks uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var next-robot-id uint u1)
(define-data-var next-task-id uint u1)

;; data maps
(define-map robots
    { robot-id: uint }
    {
        owner: principal,
        robot-name: (string-ascii 50),
        robot-type: (string-ascii 20),
        capabilities: (string-ascii 100),
        location-lat: int,
        location-lng: int,
        hourly-rate: uint,
        is-available: bool,
        reputation-score: uint,
        total-tasks: uint,
        registration-time: uint,
        last-maintenance: uint
    }
)

(define-map tasks
    { task-id: uint }
    {
        customer: principal,
        assigned-robot: uint,
        task-type: (string-ascii 20),
        description: (string-ascii 200),
        location-lat: int,
        location-lng: int,
        payment-amount: uint,
        estimated-duration: uint,
        task-status: (string-ascii 15),
        created-time: uint,
        start-time: uint,
        completion-time: uint,
        customer-rating: uint,
        requires-verification: bool
    }
)

(define-map robot-operators
    { owner: principal }
    {
        robot-count: uint,
        total-earnings: uint,
        pending-payments: uint,
        reputation: uint,
        certification-level: uint
    }
)

(define-map task-assignments
    { task-id: uint }
    { assigned-robots: (list 10 uint), assignment-time: uint, coordination-type: (string-ascii 20) }
)

(define-map maintenance-records
    { robot-id: uint, record-id: uint }
    {
        maintenance-type: (string-ascii 30),
        performed-by: principal,
        maintenance-time: uint,
        cost: uint,
        next-due: uint
    }
)

(define-map performance-metrics
    { robot-id: uint }
    {
        success-rate: uint,
        average-rating: uint,
        efficiency-score: uint,
        maintenance-score: uint,
        safety-incidents: uint
    }
)

;; public functions

;; Register a new robot
(define-public (register-robot (robot-name (string-ascii 50)) (robot-type (string-ascii 20)) (capabilities (string-ascii 100)) (location-lat int) (location-lng int) (hourly-rate uint))
    (let
        (
            (robot-id (var-get next-robot-id))
            (operator-data (default-to {
                robot-count: u0,
                total-earnings: u0,
                pending-payments: u0,
                reputation: u100,
                certification-level: u1
            } (map-get? robot-operators { owner: tx-sender })))
        )
        (asserts! (>= hourly-rate MIN_TASK_PAYMENT) ERR_INSUFFICIENT_PAYMENT)
        (asserts! (and (>= location-lat -900000) (<= location-lat 900000)) ERR_UNAUTHORIZED)
        (asserts! (and (>= location-lng -1800000) (<= location-lng 1800000)) ERR_UNAUTHORIZED)
        
        ;; Register robot
        (map-set robots
            { robot-id: robot-id }
            {
                owner: tx-sender,
                robot-name: robot-name,
                robot-type: robot-type,
                capabilities: capabilities,
                location-lat: location-lat,
                location-lng: location-lng,
                hourly-rate: hourly-rate,
                is-available: true,
                reputation-score: u100,
                total-tasks: u0,
                registration-time: stacks-block-height,
                last-maintenance: stacks-block-height
            }
        )
        
        ;; Initialize performance metrics
        (map-set performance-metrics
            { robot-id: robot-id }
            {
                success-rate: u100,
                average-rating: u100,
                efficiency-score: u100,
                maintenance-score: u100,
                safety-incidents: u0
            }
        )
        
        ;; Update operator data
        (map-set robot-operators
            { owner: tx-sender }
            (merge operator-data { robot-count: (+ (get robot-count operator-data) u1) })
        )
        
        ;; Update global counters
        (var-set total-robots (+ (var-get total-robots) u1))
        (var-set next-robot-id (+ robot-id u1))
        
        (ok robot-id)
    )
)

;; Create a new task
(define-public (create-task (task-type (string-ascii 20)) (description (string-ascii 200)) (location-lat int) (location-lng int) (estimated-duration uint) (requires-verification bool))
    (let
        (
            (task-id (var-get next-task-id))
            (payment-amount (* MIN_TASK_PAYMENT estimated-duration))
        )
        (asserts! (> estimated-duration u0) ERR_UNAUTHORIZED)
        
        ;; Create task
        (map-set tasks
            { task-id: task-id }
            {
                customer: tx-sender,
                assigned-robot: u0,
                task-type: task-type,
                description: description,
                location-lat: location-lat,
                location-lng: location-lng,
                payment-amount: payment-amount,
                estimated-duration: estimated-duration,
                task-status: "pending",
                created-time: stacks-block-height,
                start-time: u0,
                completion-time: u0,
                customer-rating: u0,
                requires-verification: requires-verification
            }
        )
        
        ;; Update global counters
        (var-set total-tasks (+ (var-get total-tasks) u1))
        (var-set next-task-id (+ task-id u1))
        
        (ok task-id)
    )
)

;; Assign robot to task
(define-public (assign-robot-to-task (task-id uint) (robot-id uint))
    (let
        (
            (task (unwrap! (map-get? tasks { task-id: task-id }) ERR_TASK_NOT_FOUND))
            (robot (unwrap! (map-get? robots { robot-id: robot-id }) ERR_ROBOT_NOT_FOUND))
        )
        (asserts! (is-eq (get owner robot) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (get is-available robot) ERR_ROBOT_UNAVAILABLE)
        (asserts! (is-eq (get task-status task) "pending") ERR_INVALID_STATUS)
        (asserts! (>= (get reputation-score robot) REPUTATION_THRESHOLD) ERR_UNAUTHORIZED)
        
        ;; Update task assignment
        (map-set tasks
            { task-id: task-id }
            (merge task {
                assigned-robot: robot-id,
                task-status: "assigned",
                start-time: stacks-block-height
            })
        )
        
        ;; Update robot availability
        (map-set robots
            { robot-id: robot-id }
            (merge robot { is-available: false })
        )
        
        (ok true)
    )
)

;; Start task execution
(define-public (start-task (task-id uint))
    (let
        (
            (task (unwrap! (map-get? tasks { task-id: task-id }) ERR_TASK_NOT_FOUND))
            (robot (unwrap! (map-get? robots { robot-id: (get assigned-robot task) }) ERR_ROBOT_NOT_FOUND))
        )
        (asserts! (is-eq (get owner robot) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get task-status task) "assigned") ERR_INVALID_STATUS)
        
        ;; Update task status
        (map-set tasks
            { task-id: task-id }
            (merge task { task-status: "in-progress" })
        )
        
        (ok true)
    )
)

;; Complete task
(define-public (complete-task (task-id uint))
    (let
        (
            (task (unwrap! (map-get? tasks { task-id: task-id }) ERR_TASK_NOT_FOUND))
            (robot (unwrap! (map-get? robots { robot-id: (get assigned-robot task) }) ERR_ROBOT_NOT_FOUND))
            (operator-data (unwrap! (map-get? robot-operators { owner: (get owner robot) }) ERR_UNAUTHORIZED))
            (payment (get payment-amount task))
            (platform-fee (/ (* payment PLATFORM_FEE_PERCENT) u100))
            (robot-payment (- payment platform-fee))
        )
        (asserts! (is-eq (get owner robot) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get task-status task) "in-progress") ERR_INVALID_STATUS)
        
        ;; Update task completion
        (map-set tasks
            { task-id: task-id }
            (merge task {
                task-status: "completed",
                completion-time: stacks-block-height
            })
        )
        
        ;; Update robot stats
        (map-set robots
            { robot-id: (get assigned-robot task) }
            (merge robot {
                is-available: true,
                total-tasks: (+ (get total-tasks robot) u1)
            })
        )
        
        ;; Process payment
        (map-set robot-operators
            { owner: (get owner robot) }
            (merge operator-data {
                total-earnings: (+ (get total-earnings operator-data) robot-payment),
                pending-payments: (+ (get pending-payments operator-data) robot-payment)
            })
        )
        
        ;; Update platform revenue
        (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
        (var-set total-completed-tasks (+ (var-get total-completed-tasks) u1))
        
        (ok robot-payment)
    )
)

;; Rate completed task
(define-public (rate-task (task-id uint) (rating uint))
    (let
        (
            (task (unwrap! (map-get? tasks { task-id: task-id }) ERR_TASK_NOT_FOUND))
            (robot (unwrap! (map-get? robots { robot-id: (get assigned-robot task) }) ERR_ROBOT_NOT_FOUND))
        )
        (asserts! (is-eq (get customer task) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get task-status task) "completed") ERR_INVALID_STATUS)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
        
        ;; Update task rating
        (map-set tasks
            { task-id: task-id }
            (merge task { customer-rating: rating })
        )
        
        ;; Update robot reputation
        (update-robot-reputation (get assigned-robot task) rating)
        
        (ok true)
    )
)

;; Claim pending payments
(define-public (claim-payments)
    (let
        (
            (operator-data (unwrap! (map-get? robot-operators { owner: tx-sender }) ERR_UNAUTHORIZED))
            (pending (get pending-payments operator-data))
        )
        (asserts! (> pending u0) ERR_INSUFFICIENT_PAYMENT)
        
        ;; Reset pending payments
        (map-set robot-operators
            { owner: tx-sender }
            (merge operator-data { pending-payments: u0 })
        )
        
        (ok pending)
    )
)

;; Update robot availability
(define-public (update-robot-availability (robot-id uint) (is-available bool))
    (let
        (
            (robot (unwrap! (map-get? robots { robot-id: robot-id }) ERR_ROBOT_NOT_FOUND))
        )
        (asserts! (is-eq (get owner robot) tx-sender) ERR_UNAUTHORIZED)
        
        (map-set robots
            { robot-id: robot-id }
            (merge robot { is-available: is-available })
        )
        
        (ok true)
    )
)

;; Record maintenance
(define-public (record-maintenance (robot-id uint) (maintenance-type (string-ascii 30)) (cost uint) (next-due uint))
    (let
        (
            (robot (unwrap! (map-get? robots { robot-id: robot-id }) ERR_ROBOT_NOT_FOUND))
            (record-id (get total-tasks robot))
        )
        (asserts! (is-eq (get owner robot) tx-sender) ERR_UNAUTHORIZED)
        
        ;; Record maintenance
        (map-set maintenance-records
            { robot-id: robot-id, record-id: record-id }
            {
                maintenance-type: maintenance-type,
                performed-by: tx-sender,
                maintenance-time: stacks-block-height,
                cost: cost,
                next-due: next-due
            }
        )
        
        ;; Update robot maintenance time
        (map-set robots
            { robot-id: robot-id }
            (merge robot { last-maintenance: stacks-block-height })
        )
        
        (ok true)
    )
)

;; read only functions

;; Get robot information
(define-read-only (get-robot (robot-id uint))
    (map-get? robots { robot-id: robot-id })
)

;; Get task information
(define-read-only (get-task (task-id uint))
    (map-get? tasks { task-id: task-id })
)

;; Get operator information
(define-read-only (get-operator (owner principal))
    (map-get? robot-operators { owner: owner })
)

;; Get performance metrics
(define-read-only (get-performance-metrics (robot-id uint))
    (map-get? performance-metrics { robot-id: robot-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-robots: (var-get total-robots),
        total-tasks: (var-get total-tasks),
        completed-tasks: (var-get total-completed-tasks),
        platform-revenue: (var-get platform-revenue)
    }
)

;; Check robot availability
(define-read-only (is-robot-available (robot-id uint))
    (match (map-get? robots { robot-id: robot-id })
        robot (get is-available robot)
        false
    )
)

;; Get maintenance record
(define-read-only (get-maintenance-record (robot-id uint) (record-id uint))
    (map-get? maintenance-records { robot-id: robot-id, record-id: record-id })
)

;; private functions

;; Update robot reputation based on rating
(define-private (update-robot-reputation (robot-id uint) (rating uint))
    (let
        (
            (robot (unwrap-panic (map-get? robots { robot-id: robot-id })))
            (current-rep (get reputation-score robot))
            (robot-tasks (get total-tasks robot))
            (normalized-rating (* rating u20)) ;; Convert 1-5 to 20-100 scale
            (new-rep (/ (+ (* current-rep robot-tasks) normalized-rating) (+ robot-tasks u1)))
        )
        (map-set robots
            { robot-id: robot-id }
            (merge robot { reputation-score: new-rep })
        )
    )
)
