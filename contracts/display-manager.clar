
;; title: display-manager
;; version: 1.0.0
;; summary: Retail Display Management System
;; description: A smart contract for managing merchandise presentations, planogram compliance, and inventory rotation in retail chains

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_PLANOGRAM (err u102))
(define-constant ERR_INVALID_ROTATION (err u103))
(define-constant ERR_STORE_NOT_FOUND (err u104))

;; data vars
(define-data-var next-planogram-id uint u1)
(define-data-var next-store-id uint u1)
(define-data-var next-display-id uint u1)

;; data maps
(define-map stores
  { store-id: uint }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    manager: principal,
    active: bool
  }
)

(define-map planograms
  { planogram-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    layout-specs: (string-ascii 200),
    compliance-score: uint,
    created-by: principal,
    active: bool
  }
)

(define-map displays
  { display-id: uint }
  {
    store-id: uint,
    planogram-id: uint,
    location: (string-ascii 50),
    installation-date: uint,
    last-rotation: uint,
    compliance-status: bool,
    rotation-schedule: uint
  }
)

(define-map inventory-items
  { item-id: (string-ascii 20), store-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    quantity: uint,
    display-position: uint,
    rotation-frequency: uint,
    last-updated: uint
  }
)

(define-map compliance-reports
  { report-id: uint }
  {
    store-id: uint,
    display-id: uint,
    compliance-score: uint,
    audit-date: uint,
    auditor: principal,
    notes: (string-ascii 200)
  }
)

;; public functions

;; Store management
(define-public (register-store (name (string-ascii 50)) (location (string-ascii 100)) (manager principal))
  (let ((store-id (var-get next-store-id)))
    (map-set stores { store-id: store-id }
      {
        name: name,
        location: location,
        manager: manager,
        active: true
      }
    )
    (var-set next-store-id (+ store-id u1))
    (ok store-id)
  )
)

;; Planogram management
(define-public (create-planogram (name (string-ascii 50)) (category (string-ascii 30)) (layout-specs (string-ascii 200)))
  (let ((planogram-id (var-get next-planogram-id)))
    (if (is-eq tx-sender CONTRACT_OWNER)
      (begin
        (map-set planograms { planogram-id: planogram-id }
          {
            name: name,
            category: category,
            layout-specs: layout-specs,
            compliance-score: u0,
            created-by: tx-sender,
            active: true
          }
        )
        (var-set next-planogram-id (+ planogram-id u1))
        (ok planogram-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Display installation
(define-public (install-display (store-id uint) (planogram-id uint) (location (string-ascii 50)) (rotation-schedule uint))
  (let ((display-id (var-get next-display-id))
        (store-exists (is-some (map-get? stores { store-id: store-id })))
        (planogram-exists (is-some (map-get? planograms { planogram-id: planogram-id }))))
    (if (and store-exists planogram-exists)
      (begin
        (map-set displays { display-id: display-id }
          {
            store-id: store-id,
            planogram-id: planogram-id,
            location: location,
            installation-date: stacks-block-height,
            last-rotation: stacks-block-height,
            compliance-status: true,
            rotation-schedule: rotation-schedule
          }
        )
        (var-set next-display-id (+ display-id u1))
        (ok display-id)
      )
      (if (not store-exists)
        ERR_STORE_NOT_FOUND
        ERR_INVALID_PLANOGRAM
      )
    )
  )
)

;; Inventory management
(define-public (add-inventory-item (item-id (string-ascii 20)) (store-id uint) (name (string-ascii 50)) 
                                  (category (string-ascii 30)) (quantity uint) (display-position uint) (rotation-frequency uint))
  (let ((store-exists (is-some (map-get? stores { store-id: store-id }))))
    (if store-exists
      (begin
        (map-set inventory-items { item-id: item-id, store-id: store-id }
          {
            name: name,
            category: category,
            quantity: quantity,
            display-position: display-position,
            rotation-frequency: rotation-frequency,
            last-updated: stacks-block-height
          }
        )
        (ok true)
      )
      ERR_STORE_NOT_FOUND
    )
  )
)

;; Rotate inventory
(define-public (rotate-inventory (display-id uint))
  (match (map-get? displays { display-id: display-id })
    display-data
    (let ((current-rotation (get last-rotation display-data))
          (schedule (get rotation-schedule display-data))
          (blocks-since-rotation (- stacks-block-height current-rotation)))
      (if (>= blocks-since-rotation schedule)
        (begin
          (map-set displays { display-id: display-id }
            (merge display-data { last-rotation: stacks-block-height })
          )
          (ok true)
        )
        ERR_INVALID_ROTATION
      )
    )
    ERR_NOT_FOUND
  )
)

;; Update compliance status
(define-public (update-compliance (display-id uint) (compliance-status bool) (score uint))
  (match (map-get? displays { display-id: display-id })
    display-data
    (begin
      (map-set displays { display-id: display-id }
        (merge display-data { compliance-status: compliance-status })
      )
      (ok true)
    )
    ERR_NOT_FOUND
  )
)

;; read only functions

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-planogram (planogram-id uint))
  (map-get? planograms { planogram-id: planogram-id })
)

(define-read-only (get-display (display-id uint))
  (map-get? displays { display-id: display-id })
)

(define-read-only (get-inventory-item (item-id (string-ascii 20)) (store-id uint))
  (map-get? inventory-items { item-id: item-id, store-id: store-id })
)

(define-read-only (get-display-compliance (display-id uint))
  (match (map-get? displays { display-id: display-id })
    display-data
    (some (get compliance-status display-data))
    none
  )
)

(define-read-only (check-rotation-due (display-id uint))
  (match (map-get? displays { display-id: display-id })
    display-data
    (let ((last-rotation (get last-rotation display-data))
          (schedule (get rotation-schedule display-data))
          (blocks-since-rotation (- stacks-block-height last-rotation)))
      (some (>= blocks-since-rotation schedule))
    )
    none
  )
)

(define-read-only (get-store-displays (store-id uint))
  ;; This is a simplified version - in practice, you'd want to iterate through displays
  ;; For demonstration, we return the store-id if it exists
  (if (is-some (map-get? stores { store-id: store-id }))
    (some store-id)
    none
  )
)

;; private functions

(define-private (is-authorized-manager (store-id uint) (caller principal))
  (match (map-get? stores { store-id: store-id })
    store-data
    (or (is-eq caller CONTRACT_OWNER) (is-eq caller (get manager store-data)))
    false
  )
)

