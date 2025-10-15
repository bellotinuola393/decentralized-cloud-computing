;; Compute Resource Marketplace Contract
;; List available computational resources, match requests with providers, handle resource allocation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u500))
(define-constant err-not-found (err u501))
(define-constant err-insufficient-resources (err u502))
(define-constant err-invalid-request (err u503))
(define-constant err-resource-unavailable (err u504))
(define-constant err-sla-violation (err u505))
(define-constant min-stake-amount u2000000) ;; 2 STX minimum stake
(define-constant platform-fee u150) ;; 1.5% platform fee

;; Data Variables
(define-data-var next-resource-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var total-compute-hours uint u0)
(define-data-var active-providers uint u0)

;; Data Maps
(define-map resource-listings uint {
  provider: principal,
  resource-type: (string-ascii 20),
  cpu-cores: uint,
  ram-gb: uint,
  gpu-count: uint,
  storage-gb: uint,
  hourly-rate: uint,
  availability: bool,
  uptime-percentage: uint,
  total-jobs-completed: uint,
  rating: uint,
  created-at: uint,
  last-heartbeat: uint
})

(define-map compute-requests uint {
  requester: principal,
  resource-requirements: {
    cpu-cores: uint,
    ram-gb: uint,
    gpu-count: uint,
    storage-gb: uint,
    duration-hours: uint
  },
  max-hourly-rate: uint,
  deadline: uint,
  status: (string-ascii 20),
  matched-resource-id: (optional uint),
  total-cost: uint,
  created-at: uint,
  started-at: (optional uint),
  completed-at: (optional uint)
})

(define-map provider-profiles principal {
  name: (string-ascii 50),
  description: (string-ascii 200),
  total-resources: uint,
  stake-amount: uint,
  reputation-score: uint,
  total-earnings: uint,
  join-date: uint,
  is-active: bool
})

(define-map sla-agreements uint {
  request-id: uint,
  resource-id: uint,
  uptime-guarantee: uint,
  performance-metrics: {
    min-cpu-performance: uint,
    min-memory-bandwidth: uint,
    max-latency: uint
  },
  penalty-rate: uint,
  bonus-rate: uint
})

(define-map resource-allocations uint {
  resource-id: uint,
  request-id: uint,
  allocated-at: uint,
  expected-completion: uint,
  actual-performance: {
    uptime-achieved: uint,
    avg-cpu-usage: uint,
    peak-memory-usage: uint,
    avg-response-time: uint
  },
  payment-escrowed: uint,
  payment-released: bool
})

(define-map provider-stakes principal {
  total-staked: uint,
  locked-amount: uint,
  penalty-deductions: uint,
  last-stake-update: uint
})

;; Public Functions

;; Register as a compute resource provider
(define-public (register-provider 
  (name (string-ascii 50))
  (description (string-ascii 200))
  (stake-amount uint))
  (begin
    (asserts! (>= stake-amount min-stake-amount) err-insufficient-resources)
    (asserts! (is-none (map-get? provider-profiles tx-sender)) err-unauthorized)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Register provider profile
    (map-set provider-profiles tx-sender {
      name: name,
      description: description,
      total-resources: u0,
      stake-amount: stake-amount,
      reputation-score: u100, ;; Starting reputation
      total-earnings: u0,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Initialize stake record
    (map-set provider-stakes tx-sender {
      total-staked: stake-amount,
      locked-amount: u0,
      penalty-deductions: u0,
      last-stake-update: stacks-block-height
    })
    
    (var-set active-providers (+ (var-get active-providers) u1))
    (ok true)
  )
)

;; List computational resources
(define-public (list-resource
  (resource-type (string-ascii 20))
  (cpu-cores uint)
  (ram-gb uint)
  (gpu-count uint)
  (storage-gb uint)
  (hourly-rate uint))
  (let 
    (
      (resource-id (var-get next-resource-id))
      (provider (unwrap! (map-get? provider-profiles tx-sender) err-not-found))
    )
    (asserts! (get is-active provider) err-unauthorized)
    (asserts! (> hourly-rate u0) err-invalid-request)
    
    ;; Create resource listing
    (map-set resource-listings resource-id {
      provider: tx-sender,
      resource-type: resource-type,
      cpu-cores: cpu-cores,
      ram-gb: ram-gb,
      gpu-count: gpu-count,
      storage-gb: storage-gb,
      hourly-rate: hourly-rate,
      availability: true,
      uptime-percentage: u100,
      total-jobs-completed: u0,
      rating: u100,
      created-at: stacks-block-height,
      last-heartbeat: stacks-block-height
    })
    
    ;; Update provider stats
    (map-set provider-profiles tx-sender (merge provider {
      total-resources: (+ (get total-resources provider) u1)
    }))
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Request computational resources
(define-public (request-compute-resources
  (cpu-cores uint)
  (ram-gb uint)
  (gpu-count uint)
  (storage-gb uint)
  (duration-hours uint)
  (max-hourly-rate uint)
  (deadline uint))
  (let 
    (
      (request-id (var-get next-request-id))
      (total-budget (* max-hourly-rate duration-hours))
    )
    (asserts! (> deadline stacks-block-height) err-invalid-request)
    (asserts! (> duration-hours u0) err-invalid-request)
    (asserts! (> total-budget u0) err-invalid-request)
    
    ;; Escrow payment
    (try! (stx-transfer? total-budget tx-sender (as-contract tx-sender)))
    
    ;; Create compute request
    (map-set compute-requests request-id {
      requester: tx-sender,
      resource-requirements: {
        cpu-cores: cpu-cores,
        ram-gb: ram-gb,
        gpu-count: gpu-count,
        storage-gb: storage-gb,
        duration-hours: duration-hours
      },
      max-hourly-rate: max-hourly-rate,
      deadline: deadline,
      status: "pending",
      matched-resource-id: none,
      total-cost: total-budget,
      created-at: stacks-block-height,
      started-at: none,
      completed-at: none
    })
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Match request with available resource
(define-public (match-resource-request (request-id uint) (resource-id uint))
  (let 
    (
      (request (unwrap! (map-get? compute-requests request-id) err-not-found))
      (resource (unwrap! (map-get? resource-listings resource-id) err-not-found))
      (requirements (get resource-requirements request))
    )
    (asserts! (or (is-eq tx-sender (get requester request)) 
                  (is-eq tx-sender (get provider resource))) err-unauthorized)
    (asserts! (is-eq (get status request) "pending") err-invalid-request)
    (asserts! (get availability resource) err-resource-unavailable)
    
    ;; Verify resource meets requirements
    (asserts! (>= (get cpu-cores resource) (get cpu-cores requirements)) err-insufficient-resources)
    (asserts! (>= (get ram-gb resource) (get ram-gb requirements)) err-insufficient-resources)
    (asserts! (>= (get gpu-count resource) (get gpu-count requirements)) err-insufficient-resources)
    (asserts! (>= (get storage-gb resource) (get storage-gb requirements)) err-insufficient-resources)
    (asserts! (<= (get hourly-rate resource) (get max-hourly-rate request)) err-insufficient-resources)
    
    ;; Create allocation
    (let 
      (
        (actual-cost (* (get hourly-rate resource) (get duration-hours requirements)))
        (expected-completion (+ stacks-block-height (* (get duration-hours requirements) u6))) ;; Assuming 6 blocks per hour
      )
      
      ;; Update request status
      (map-set compute-requests request-id (merge request {
        status: "matched",
        matched-resource-id: (some resource-id),
        total-cost: actual-cost,
        started-at: (some stacks-block-height)
      }))
      
      ;; Mark resource as unavailable
      (map-set resource-listings resource-id (merge resource {
        availability: false,
        last-heartbeat: stacks-block-height
      }))
      
      ;; Create resource allocation
      (map-set resource-allocations request-id {
        resource-id: resource-id,
        request-id: request-id,
        allocated-at: stacks-block-height,
        expected-completion: expected-completion,
        actual-performance: {
          uptime-achieved: u0,
          avg-cpu-usage: u0,
          peak-memory-usage: u0,
          avg-response-time: u0
        },
        payment-escrowed: actual-cost,
        payment-released: false
      })
      
      ;; Return excess payment if any
      (let 
        (
          (excess-payment (- (get total-cost request) actual-cost))
        )
        (if (> excess-payment u0)
          (try! (as-contract (stx-transfer? excess-payment tx-sender (get requester request))))
          true
        )
      )
    )
    
    (ok true)
  )
)

;; Complete job and release payment
(define-public (complete-job (request-id uint))
  (let 
    (
      (request (unwrap! (map-get? compute-requests request-id) err-not-found))
      (allocation (unwrap! (map-get? resource-allocations request-id) err-not-found))
      (resource (unwrap! (map-get? resource-listings (get resource-id allocation)) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get requester request)) 
                  (is-eq tx-sender (get provider resource))) err-unauthorized)
    (asserts! (is-eq (get status request) "matched") err-invalid-request)
    (asserts! (not (get payment-released allocation)) err-invalid-request)
    
    ;; Calculate payment distribution
    (let 
      (
        (payment-amount (get payment-escrowed allocation))
        (platform-fee-amount (/ (* payment-amount platform-fee) u10000))
        (provider-payment (- payment-amount platform-fee-amount))
      )
      
      ;; Pay provider
      (try! (as-contract (stx-transfer? provider-payment tx-sender (get provider resource))))
      
      ;; Update request status
      (map-set compute-requests request-id (merge request {
        status: "completed",
        completed-at: (some stacks-block-height)
      }))
      
      ;; Update allocation
      (map-set resource-allocations request-id (merge allocation {
        payment-released: true
      }))
      
      ;; Make resource available again
      (map-set resource-listings (get resource-id allocation) (merge resource {
        availability: true,
        total-jobs-completed: (+ (get total-jobs-completed resource) u1),
        last-heartbeat: stacks-block-height
      }))
      
      ;; Update provider earnings
      (let 
        (
          (provider-profile (unwrap-panic (map-get? provider-profiles (get provider resource))))
        )
        (map-set provider-profiles (get provider resource) (merge provider-profile {
          total-earnings: (+ (get total-earnings provider-profile) provider-payment)
        }))
      )
      
      (var-set total-compute-hours (+ (var-get total-compute-hours) (get duration-hours (get resource-requirements request))))
    )
    
    (ok true)
  )
)

;; Update resource heartbeat
(define-public (update-heartbeat (resource-id uint))
  (let 
    (
      (resource (unwrap! (map-get? resource-listings resource-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider resource)) err-unauthorized)
    
    (map-set resource-listings resource-id (merge resource {
      last-heartbeat: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Update resource availability
(define-public (update-availability (resource-id uint) (available bool))
  (let 
    (
      (resource (unwrap! (map-get? resource-listings resource-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider resource)) err-unauthorized)
    
    (map-set resource-listings resource-id (merge resource {
      availability: available,
      last-heartbeat: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Rate completed job
(define-public (rate-provider (request-id uint) (rating uint))
  (let 
    (
      (request (unwrap! (map-get? compute-requests request-id) err-not-found))
      (allocation (unwrap! (map-get? resource-allocations request-id) err-not-found))
      (resource (unwrap! (map-get? resource-listings (get resource-id allocation)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get requester request)) err-unauthorized)
    (asserts! (is-eq (get status request) "completed") err-invalid-request)
    (asserts! (<= rating u100) err-invalid-request)
    
    ;; Update resource rating
    (let 
      (
        (current-rating (get rating resource))
        (total-jobs (get total-jobs-completed resource))
        (new-rating (if (> total-jobs u1)
                      (/ (+ (* current-rating (- total-jobs u1)) rating) total-jobs)
                      rating))
      )
      (map-set resource-listings (get resource-id allocation) (merge resource {
        rating: new-rating
      }))
    )
    
    (ok true)
  )
)

;; Read Only Functions

(define-read-only (get-resource-listing (resource-id uint))
  (map-get? resource-listings resource-id)
)

(define-read-only (get-compute-request (request-id uint))
  (map-get? compute-requests request-id)
)

(define-read-only (get-provider-profile (provider principal))
  (map-get? provider-profiles provider)
)

(define-read-only (get-resource-allocation (request-id uint))
  (map-get? resource-allocations request-id)
)

(define-read-only (get-provider-stake (provider principal))
  (map-get? provider-stakes provider)
)

(define-read-only (calculate-estimated-cost (hourly-rate uint) (duration-hours uint))
  (let 
    (
      (base-cost (* hourly-rate duration-hours))
      (platform-fee-amount (/ (* base-cost platform-fee) u10000))
    )
    {
      base-cost: base-cost,
      platform-fee: platform-fee-amount,
      total-cost: (+ base-cost platform-fee-amount)
    }
  )
)

(define-read-only (get-marketplace-stats)
  {
    next-resource-id: (var-get next-resource-id),
    next-request-id: (var-get next-request-id),
    total-compute-hours: (var-get total-compute-hours),
    active-providers: (var-get active-providers),
    platform-fee: platform-fee
  }
)

