;; Infrastructure Usage Tracker Contract
;; Manages utilities infrastructure usage tracking and access rights

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PARAMS (err u102))
(define-constant ERR-UNAUTHORIZED (err u103))

;; Data Variables
(define-data-var next-infrastructure-id uint u1)
(define-data-var next-usage-id uint u1)

;; Data Maps
;; Infrastructure assets registry
(define-map infrastructure-assets
  uint ;; asset-id
  {
    asset-name: (string-ascii 64),
    asset-type: (string-ascii 32), ;; electric, water, gas
    capacity: uint,
    owner-utility: principal,
    shared-utilities: (list 5 principal),
    location: (string-ascii 64),
    installation-date: uint,
    maintenance-schedule: uint,
    operational-status: (string-ascii 16)
  }
)

;; Usage tracking records
(define-map usage-records
  uint ;; usage-id
  {
    asset-id: uint,
    utility-user: principal,
    usage-amount: uint,
    usage-period: uint,
    cost-allocation: uint,
    recorded-at: uint
  }
)

;; Access rights management
(define-map access-rights
  { asset-id: uint, utility: principal }
  {
    access-level: (string-ascii 16),
    usage-limit: uint,
    cost-share-percentage: uint,
    granted-at: uint,
    expires-at: uint
  }
)

;; Authorization
(define-map authorized-utilities principal bool)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-utilities caller))
  )
)

(define-private (get-next-infrastructure-id)
  (let ((current-id (var-get next-infrastructure-id)))
    (var-set next-infrastructure-id (+ current-id u1))
    current-id
  )
)

(define-private (get-next-usage-id)
  (let ((current-id (var-get next-usage-id)))
    (var-set next-usage-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Register infrastructure asset
(define-public (register-infrastructure
  (asset-name (string-ascii 64))
  (asset-type (string-ascii 32))
  (capacity uint)
  (location (string-ascii 64))
  (maintenance-schedule uint)
)
  (let ((asset-id (get-next-infrastructure-id)))
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> capacity u0) ERR-INVALID-PARAMS)
    
    (map-set infrastructure-assets asset-id {
      asset-name: asset-name,
      asset-type: asset-type,
      capacity: capacity,
      owner-utility: tx-sender,
      shared-utilities: (list),
      location: location,
      installation-date: burn-block-height,
      maintenance-schedule: maintenance-schedule,
      operational-status: "active"
    })
    
    (ok asset-id)
  )
)

;; Grant access rights to utility
(define-public (grant-access
  (asset-id uint)
  (utility principal)
  (access-level (string-ascii 16))
  (usage-limit uint)
  (cost-share-percentage uint)
  (duration uint)
)
  (let ((asset (map-get? infrastructure-assets asset-id)))
    (asserts! (is-some asset) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner-utility (unwrap-panic asset))) ERR-UNAUTHORIZED)
    (asserts! (<= cost-share-percentage u100) ERR-INVALID-PARAMS)
    
    (map-set access-rights
      { asset-id: asset-id, utility: utility }
      {
        access-level: access-level,
        usage-limit: usage-limit,
        cost-share-percentage: cost-share-percentage,
        granted-at: burn-block-height,
        expires-at: (+ burn-block-height duration)
      }
    )
    
    (ok true)
  )
)

;; Record infrastructure usage
(define-public (record-usage
  (asset-id uint)
  (usage-amount uint)
  (usage-period uint)
)
  (let 
    (
      (usage-id (get-next-usage-id))
      (access (map-get? access-rights { asset-id: asset-id, utility: tx-sender }))
    )
    (asserts! (is-some access) ERR-UNAUTHORIZED)
    (asserts! (> usage-amount u0) ERR-INVALID-PARAMS)
    
    (let 
      (
        (access-data (unwrap-panic access))
        (cost-allocation (* usage-amount (get cost-share-percentage access-data)))
      )
      (asserts! (<= usage-amount (get usage-limit access-data)) ERR-INVALID-PARAMS)
      
      (map-set usage-records usage-id {
        asset-id: asset-id,
        utility-user: tx-sender,
        usage-amount: usage-amount,
        usage-period: usage-period,
        cost-allocation: (/ cost-allocation u100),
        recorded-at: burn-block-height
      })
      
      (ok usage-id)
    )
  )
)

;; Update maintenance schedule
(define-public (update-maintenance-schedule
  (asset-id uint)
  (new-schedule uint)
)
  (let ((asset (map-get? infrastructure-assets asset-id)))
    (asserts! (is-some asset) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner-utility (unwrap-panic asset))) ERR-UNAUTHORIZED)
    
    (let ((asset-data (unwrap-panic asset)))
      (map-set infrastructure-assets asset-id
        (merge asset-data { maintenance-schedule: new-schedule })
      )
      
      (ok true)
    )
  )
)

;; Authorize utility
(define-public (authorize-utility (utility principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-utilities utility true)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-infrastructure-asset (asset-id uint))
  (map-get? infrastructure-assets asset-id)
)

(define-read-only (get-usage-record (usage-id uint))
  (map-get? usage-records usage-id)
)

(define-read-only (get-access-rights (asset-id uint) (utility principal))
  (map-get? access-rights { asset-id: asset-id, utility: utility })
)

(define-read-only (calculate-total-usage (asset-id uint) (period uint))
  ;; Simplified calculation - in practice would aggregate all usage records
  (ok u1000)
)

