;; Distributed Task Scheduler Contract
;; Schedule and distribute computing tasks across network, verify completion, handle fault tolerance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u600))
(define-constant err-not-found (err u601))
(define-constant err-task-not-ready (err u602))
(define-constant err-invalid-task (err u603))
(define-constant err-task-failed (err u604))
(define-constant err-insufficient-nodes (err u605))
(define-constant min-redundancy u2) ;; Minimum 2 nodes for redundancy
(define-constant max-task-duration u1440) ;; 1440 blocks (~1 day max)
(define-constant reward-base u100000) ;; 0.1 STX base reward

;; Data Variables
(define-data-var next-task-id uint u1)
(define-data-var next-execution-id uint u1)
(define-data-var total-tasks-completed uint u0)
(define-data-var total-rewards-distributed uint u0)

;; Data Maps
(define-map compute-tasks uint {
  submitter: principal,
  task-type: (string-ascii 50),
  task-data: (string-ascii 500),
  resource-requirements: {
    cpu-intensity: uint,
    memory-required: uint,
    estimated-duration: uint
  },
  redundancy-level: uint,
  reward-per-execution: uint,
  max-execution-time: uint,
  status: (string-ascii 20),
  created-at: uint,
  deadline: uint,
  priority: uint
})

(define-map task-executions uint {
  task-id: uint,
  executor: principal,
  status: (string-ascii 20),
  result-hash: (optional (buff 32)),
  started-at: uint,
  completed-at: (optional uint),
  execution-time: (optional uint),
  gas-consumed: uint,
  error-message: (optional (string-ascii 200))
})

(define-map task-results uint {
  task-id: uint,
  consensus-result: (buff 32),
  consensus-reached: bool,
  total-executions: uint,
  successful-executions: uint,
  failed-executions: uint,
  average-execution-time: uint,
  finalized-at: uint
})

(define-map compute-nodes principal {
  node-name: (string-ascii 50),
  capabilities: {
    max-cpu-intensity: uint,
    max-memory: uint,
    supported-task-types: (list 5 (string-ascii 50))
  },
  performance-metrics: {
    total-tasks-executed: uint,
    success-rate: uint,
    average-execution-time: uint,
    reliability-score: uint
  },
  status: (string-ascii 20),
  last-heartbeat: uint,
  total-rewards-earned: uint
})

(define-map task-assignments {task-id: uint, node: principal} {
  assigned-at: uint,
  expected-completion: uint,
  attempts: uint,
  max-attempts: uint
})

(define-map fault-tolerance-config uint {
  task-id: uint,
  primary-nodes: (list 5 principal),
  backup-nodes: (list 5 principal),
  consensus-threshold: uint,
  retry-attempts: uint,
  failure-threshold: uint
})

;; Public Functions

;; Register as a compute node
(define-public (register-compute-node
  (node-name (string-ascii 50))
  (max-cpu-intensity uint)
  (max-memory uint)
  (supported-task-types (list 5 (string-ascii 50))))
  (begin
    (asserts! (is-none (map-get? compute-nodes tx-sender)) err-unauthorized)
    
    (map-set compute-nodes tx-sender {
      node-name: node-name,
      capabilities: {
        max-cpu-intensity: max-cpu-intensity,
        max-memory: max-memory,
        supported-task-types: supported-task-types
      },
      performance-metrics: {
        total-tasks-executed: u0,
        success-rate: u100,
        average-execution-time: u0,
        reliability-score: u100
      },
      status: "active",
      last-heartbeat: stacks-block-height,
      total-rewards-earned: u0
    })
    
    (ok true)
  )
)

;; Submit a computational task
(define-public (submit-task
  (task-type (string-ascii 50))
  (task-data (string-ascii 500))
  (cpu-intensity uint)
  (memory-required uint)
  (estimated-duration uint)
  (redundancy-level uint)
  (reward-per-execution uint)
  (deadline uint)
  (priority uint))
  (let 
    (
      (task-id (var-get next-task-id))
    )
    (asserts! (>= redundancy-level min-redundancy) err-invalid-task)
    (asserts! (<= estimated-duration max-task-duration) err-invalid-task)
    (asserts! (> deadline stacks-block-height) err-invalid-task)
    (asserts! (> reward-per-execution u0) err-invalid-task)
    
    ;; Escrow total reward (redundancy-level * reward-per-execution)
    (let 
      (
        (total-reward (* redundancy-level reward-per-execution))
      )
      (try! (stx-transfer? total-reward tx-sender (as-contract tx-sender)))
      
      ;; Create task
      (map-set compute-tasks task-id {
        submitter: tx-sender,
        task-type: task-type,
        task-data: task-data,
        resource-requirements: {
          cpu-intensity: cpu-intensity,
          memory-required: memory-required,
          estimated-duration: estimated-duration
        },
        redundancy-level: redundancy-level,
        reward-per-execution: reward-per-execution,
        max-execution-time: (+ stacks-block-height estimated-duration),
        status: "pending",
        created-at: stacks-block-height,
        deadline: deadline,
        priority: priority
      })
      
      ;; Initialize task result tracking
      (map-set task-results task-id {
        task-id: task-id,
        consensus-result: 0x,
        consensus-reached: false,
        total-executions: u0,
        successful-executions: u0,
        failed-executions: u0,
        average-execution-time: u0,
        finalized-at: u0
      })
    )
    
    (var-set next-task-id (+ task-id u1))
    (ok task-id)
  )
)

;; Assign task to compute nodes
(define-public (assign-task (task-id uint) (nodes (list 5 principal)))
  (let 
    (
      (task (unwrap! (map-get? compute-tasks task-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get submitter task)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (is-eq (get status task) "pending") err-task-not-ready)
    (asserts! (>= (len nodes) (get redundancy-level task)) err-insufficient-nodes)
    
    ;; Verify nodes can handle the task
    (asserts! (verify-node-capabilities nodes task) err-invalid-task)
    
    ;; Create assignments
    (assign-to-nodes task-id nodes)
    
    ;; Update task status
    (map-set compute-tasks task-id (merge task {
      status: "assigned"
    }))
    
    ;; Set up fault tolerance configuration
    (map-set fault-tolerance-config task-id {
      task-id: task-id,
      primary-nodes: nodes,
      backup-nodes: (list),
      consensus-threshold: (/ (* (len nodes) u67) u100), ;; 67% consensus
      retry-attempts: u3,
      failure-threshold: u2
    })
    
    (ok true)
  )
)

;; Execute assigned task
(define-public (execute-task (task-id uint) (result-hash (buff 32)))
  (let 
    (
      (task (unwrap! (map-get? compute-tasks task-id) err-not-found))
      (execution-id (var-get next-execution-id))
      (assignment-key {task-id: task-id, node: tx-sender})
      (assignment (unwrap! (map-get? task-assignments assignment-key) err-unauthorized))
    )
    (asserts! (or (is-eq (get status task) "assigned") (is-eq (get status task) "executing")) err-task-not-ready)
    (asserts! (< stacks-block-height (get deadline task)) err-task-failed)
    
    ;; Record execution
    (map-set task-executions execution-id {
      task-id: task-id,
      executor: tx-sender,
      status: "completed",
      result-hash: (some result-hash),
      started-at: (get assigned-at assignment),
      completed-at: (some stacks-block-height),
      execution-time: (some (- stacks-block-height (get assigned-at assignment))),
      gas-consumed: u0,
      error-message: none
    })
    
    ;; Update task status
    (map-set compute-tasks task-id (merge task {
      status: "executing"
    }))
    
    ;; Update node performance metrics
    (update-node-performance tx-sender true (- stacks-block-height (get assigned-at assignment)))
    
    ;; Check if consensus is reached
    (check-task-consensus task-id)
    
    (var-set next-execution-id (+ execution-id u1))
    (ok execution-id)
  )
)

;; Report task execution failure
(define-public (report-task-failure (task-id uint) (error-message (string-ascii 200)))
  (let 
    (
      (task (unwrap! (map-get? compute-tasks task-id) err-not-found))
      (execution-id (var-get next-execution-id))
      (assignment-key {task-id: task-id, node: tx-sender})
      (assignment (unwrap! (map-get? task-assignments assignment-key) err-unauthorized))
    )
    (asserts! (or (is-eq (get status task) "assigned") (is-eq (get status task) "executing")) err-task-not-ready)
    
    ;; Record failed execution
    (map-set task-executions execution-id {
      task-id: task-id,
      executor: tx-sender,
      status: "failed",
      result-hash: none,
      started-at: (get assigned-at assignment),
      completed-at: (some stacks-block-height),
      execution-time: (some (- stacks-block-height (get assigned-at assignment))),
      gas-consumed: u0,
      error-message: (some error-message)
    })
    
    ;; Update node performance metrics
    (update-node-performance tx-sender false (- stacks-block-height (get assigned-at assignment)))
    
    ;; Trigger retry mechanism
    (retry-task-execution task-id tx-sender)
    
    (var-set next-execution-id (+ execution-id u1))
    (ok execution-id)
  )
)

;; Finalize task and distribute rewards
(define-public (finalize-task (task-id uint))
  (let 
    (
      (task (unwrap! (map-get? compute-tasks task-id) err-not-found))
      (result (unwrap! (map-get? task-results task-id) err-not-found))
    )
    (asserts! (get consensus-reached result) err-task-not-ready)
    (asserts! (is-eq (get status task) "executing") err-task-not-ready)
    
    ;; Update task status
    (map-set compute-tasks task-id (merge task {
      status: "completed"
    }))
    
    ;; Distribute rewards to successful executors
    (distribute-task-rewards task-id)
    
    ;; Update global stats
    (var-set total-tasks-completed (+ (var-get total-tasks-completed) u1))
    
    (ok true)
  )
)

;; Update node heartbeat
(define-public (update-heartbeat)
  (let 
    (
      (node (unwrap! (map-get? compute-nodes tx-sender) err-not-found))
    )
    (map-set compute-nodes tx-sender (merge node {
      last-heartbeat: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Private Functions

(define-private (verify-node-capabilities (nodes (list 5 principal)) (task {submitter: principal, task-type: (string-ascii 50), task-data: (string-ascii 500), resource-requirements: {cpu-intensity: uint, memory-required: uint, estimated-duration: uint}, redundancy-level: uint, reward-per-execution: uint, max-execution-time: uint, status: (string-ascii 20), created-at: uint, deadline: uint, priority: uint}))
  ;; Simplified verification - would check each node's capabilities
  true
)

(define-private (assign-to-nodes (task-id uint) (nodes (list 5 principal)))
  ;; Simplified assignment - would iterate through nodes and create assignments
  true
)

(define-private (update-node-performance (node principal) (success bool) (execution-time uint))
  (let 
    (
      (node-data (unwrap! (map-get? compute-nodes node) false))
      (metrics (get performance-metrics node-data))
      (total-tasks (get total-tasks-executed metrics))
      (current-success-rate (get success-rate metrics))
    )
    (let 
      (
        (new-total-tasks (+ total-tasks u1))
        (new-success-rate (if success
          (/ (+ (* current-success-rate total-tasks) u100) new-total-tasks)
          (/ (* current-success-rate total-tasks) new-total-tasks)
        ))
      )
      (map-set compute-nodes node (merge node-data {
        performance-metrics: (merge metrics {
          total-tasks-executed: new-total-tasks,
          success-rate: new-success-rate,
          average-execution-time: (/ (+ (* (get average-execution-time metrics) total-tasks) execution-time) new-total-tasks)
        })
      }))
    )
  )
)

(define-private (check-task-consensus (task-id uint))
  ;; Simplified consensus check - would verify if enough nodes agree on result
  (let 
    (
      (result (unwrap! (map-get? task-results task-id) false))
    )
    (if (>= (get successful-executions result) u2) ;; Simple threshold
      (map-set task-results task-id (merge result {
        consensus-reached: true,
        finalized-at: stacks-block-height
      }))
      true
    )
  )
)

(define-private (retry-task-execution (task-id uint) (failed-node principal))
  ;; Simplified retry mechanism - would reassign task to backup nodes
  true
)

(define-private (distribute-task-rewards (task-id uint))
  ;; Simplified reward distribution - would pay successful executors
  (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-base))
)

;; Read Only Functions

(define-read-only (get-compute-task (task-id uint))
  (map-get? compute-tasks task-id)
)

(define-read-only (get-task-execution (execution-id uint))
  (map-get? task-executions execution-id)
)

(define-read-only (get-task-result (task-id uint))
  (map-get? task-results task-id)
)

(define-read-only (get-compute-node (node principal))
  (map-get? compute-nodes node)
)

(define-read-only (get-task-assignment (task-id uint) (node principal))
  (map-get? task-assignments {task-id: task-id, node: node})
)

(define-read-only (get-fault-tolerance-config (task-id uint))
  (map-get? fault-tolerance-config task-id)
)

(define-read-only (calculate-task-cost (redundancy-level uint) (reward-per-execution uint))
  (* redundancy-level reward-per-execution)
)

(define-read-only (get-scheduler-stats)
  {
    next-task-id: (var-get next-task-id),
    next-execution-id: (var-get next-execution-id),
    total-tasks-completed: (var-get total-tasks-completed),
    total-rewards-distributed: (var-get total-rewards-distributed)
  }
)

