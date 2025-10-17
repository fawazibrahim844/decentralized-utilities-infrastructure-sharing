;; Cost Allocation Calculator Contract
;; Manages fair cost distribution and billing for shared infrastructure

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PARAMS (err u202))
(define-constant ERR-UNAUTHORIZED (err u203))

;; Data Variables
(define-data-var next-billing-id uint u1)
(define-data-var next-cost-id uint u1)

;; Data Maps
;; Cost tracking records
(define-map cost-records
  uint ;; cost-id
  {
    asset-id: uint,
    cost-type: (string-ascii 32), ;; maintenance, operation, capital
    total-cost: uint,
    billing-period: uint,
    recorded-by: principal,
    recorded-at: uint
  }
)

;; Billing calculations
(define-map billing-records
  uint ;; billing-id
  {
    asset-id: uint,
    utility: principal,
    usage-amount: uint,
    cost-share: uint,
    billing-period: uint,
    payment-status: (string-ascii 16),
    due-date: uint
  }
)

;; Usage patterns analysis
(define-map usage-patterns
  { asset-id: uint, utility: principal, period: uint }
  {
    total-usage: uint,
    peak-usage: uint,
    off-peak-usage: uint,
    average-daily: uint,
    cost-efficiency: uint
  }
)

;; Maintenance cost sharing
(define-map maintenance-costs
  { asset-id: uint, period: uint }
  {
    total-maintenance-cost: uint,
    participating-utilities: (list 5 principal),
    cost-per-utility: uint,
    maintenance-type: (string-ascii 32)
  }
)

;; Authorization
(define-map authorized-calculators principal bool)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-calculators caller))
  )
)

(define-private (get-next-billing-id)
  (let ((current-id (var-get next-billing-id)))
    (var-set next-billing-id (+ current-id u1))
    current-id
  )
)

(define-private (get-next-cost-id)
  (let ((current-id (var-get next-cost-id)))
    (var-set next-cost-id (+ current-id u1))
    current-id
  )
)

(define-private (calculate-cost-share (usage-amount uint) (total-usage uint) (total-cost uint))
  (if (> total-usage u0)
    (/ (* usage-amount total-cost) total-usage)
    u0
  )
)

;; Public Functions

;; Record infrastructure costs
(define-public (record-cost
  (asset-id uint)
  (cost-type (string-ascii 32))
  (total-cost uint)
  (billing-period uint)
)
  (let ((cost-id (get-next-cost-id)))
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> total-cost u0) ERR-INVALID-PARAMS)
    
    (map-set cost-records cost-id {
      asset-id: asset-id,
      cost-type: cost-type,
      total-cost: total-cost,
      billing-period: billing-period,
      recorded-by: tx-sender,
      recorded-at: burn-block-height
    })
    
    (ok cost-id)
  )
)

;; Calculate and create billing record
(define-public (calculate-billing
  (asset-id uint)
  (utility principal)
  (usage-amount uint)
  (total-usage uint)
  (total-cost uint)
  (billing-period uint)
)
  (let 
    (
      (billing-id (get-next-billing-id))
      (cost-share (calculate-cost-share usage-amount total-usage total-cost))
    )
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> usage-amount u0) (> total-usage u0)) ERR-INVALID-PARAMS)
    
    (map-set billing-records billing-id {
      asset-id: asset-id,
      utility: utility,
      usage-amount: usage-amount,
      cost-share: cost-share,
      billing-period: billing-period,
      payment-status: "pending",
      due-date: (+ burn-block-height u720) ;; 30 days
    })
    
    (ok billing-id)
  )
)

;; Update payment status
(define-public (update-payment-status
  (billing-id uint)
  (new-status (string-ascii 16))
)
  (let ((billing (map-get? billing-records billing-id)))
    (asserts! (is-some billing) ERR-NOT-FOUND)
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    
    (let ((billing-data (unwrap-panic billing)))
      (map-set billing-records billing-id
        (merge billing-data { payment-status: new-status })
      )
      
      (ok true)
    )
  )
)

;; Analyze usage patterns
(define-public (analyze-usage-patterns
  (asset-id uint)
  (utility principal)
  (period uint)
  (total-usage uint)
  (peak-usage uint)
  (off-peak-usage uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (>= total-usage (+ peak-usage off-peak-usage)) ERR-INVALID-PARAMS)
    
    (let 
      (
        (average-daily (/ total-usage u30)) ;; Assume 30-day period
        (cost-efficiency (/ (* off-peak-usage u100) total-usage))
      )
      (map-set usage-patterns
        { asset-id: asset-id, utility: utility, period: period }
        {
          total-usage: total-usage,
          peak-usage: peak-usage,
          off-peak-usage: off-peak-usage,
          average-daily: average-daily,
          cost-efficiency: cost-efficiency
        }
      )
      
      (ok true)
    )
  )
)

;; Set maintenance cost sharing
(define-public (set-maintenance-cost-sharing
  (asset-id uint)
  (period uint)
  (total-cost uint)
  (participating-utilities (list 5 principal))
  (maintenance-type (string-ascii 32))
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> total-cost u0) ERR-INVALID-PARAMS)
    
    (let 
      (
        (utility-count (len participating-utilities))
        (cost-per-utility (/ total-cost utility-count))
      )
      (map-set maintenance-costs
        { asset-id: asset-id, period: period }
        {
          total-maintenance-cost: total-cost,
          participating-utilities: participating-utilities,
          cost-per-utility: cost-per-utility,
          maintenance-type: maintenance-type
        }
      )
      
      (ok true)
    )
  )
)

;; Authorize calculator
(define-public (authorize-calculator (calculator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-calculators calculator true)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-cost-record (cost-id uint))
  (map-get? cost-records cost-id)
)

(define-read-only (get-billing-record (billing-id uint))
  (map-get? billing-records billing-id)
)

(define-read-only (get-usage-patterns (asset-id uint) (utility principal) (period uint))
  (map-get? usage-patterns { asset-id: asset-id, utility: utility, period: period })
)

(define-read-only (get-maintenance-costs (asset-id uint) (period uint))
  (map-get? maintenance-costs { asset-id: asset-id, period: period })
)

(define-read-only (calculate-fair-share (usage uint) (total-usage uint) (total-cost uint))
  (ok (calculate-cost-share usage total-usage total-cost))
)

