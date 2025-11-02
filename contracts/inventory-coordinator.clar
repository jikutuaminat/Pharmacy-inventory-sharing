;; title: inventory-coordinator
;; version: 1.0.0
;; summary: Coordinates pharmacy inventory sharing and medication transfers
;; description: Manages pharmacy inventory tracking, transfer requests, shortage management, and stock optimization

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-not-found (err u601))
(define-constant err-unauthorized (err u602))
(define-constant err-insufficient-stock (err u603))
(define-constant err-invalid-quantity (err u604))
(define-constant err-transfer-pending (err u605))

;; Data Variables
(define-data-var total-pharmacies uint u0)
(define-data-var total-medications uint u0)
(define-data-var total-transfers uint u0)
(define-data-var total-shortages-resolved uint u0)

;; Data Maps

;; Pharmacy registration
(define-map pharmacies
  principal
  {
    pharmacy-name: (string-ascii 100),
    location: (string-ascii 100),
    license-number: (string-ascii 50),
    registered-at: uint,
    is-verified: bool,
    total-transfers-sent: uint,
    total-transfers-received: uint
  }
)

;; Medication catalog
(define-map medications
  uint
  {
    medication-name: (string-ascii 100),
    ndc-code: (string-ascii 20),
    dosage-form: (string-ascii 30),
    strength: (string-ascii 20),
    added-at: uint,
    added-by: principal
  }
)

;; Pharmacy inventory
(define-map inventory
  { pharmacy: principal, medication-id: uint }
  {
    quantity: uint,
    reorder-level: uint,
    max-stock: uint,
    last-updated: uint,
    expiry-date: uint
  }
)

;; Transfer requests
(define-map transfer-requests
  uint
  {
    medication-id: uint,
    from-pharmacy: principal,
    to-pharmacy: principal,
    quantity: uint,
    requested-at: uint,
    status: (string-ascii 15),
    completed-at: (optional uint),
    reason: (string-ascii 100)
  }
)

;; Shortage alerts
(define-map shortage-alerts
  { pharmacy: principal, medication-id: uint }
  {
    alert-level: uint,
    created-at: uint,
    resolved: bool,
    resolved-at: (optional uint)
  }
)

;; Network statistics
(define-map medication-network-stats
  uint
  {
    total-network-quantity: uint,
    pharmacies-with-stock: uint,
    average-stock-level: uint,
    last-updated: uint
  }
)

;; Public Functions

;; Register pharmacy
(define-public (register-pharmacy
    (pharmacy-name (string-ascii 100))
    (location (string-ascii 100))
    (license-number (string-ascii 50)))
  (begin
    (map-set pharmacies tx-sender {
      pharmacy-name: pharmacy-name,
      location: location,
      license-number: license-number,
      registered-at: block-height,
      is-verified: false,
      total-transfers-sent: u0,
      total-transfers-received: u0
    })
    (var-set total-pharmacies (+ (var-get total-pharmacies) u1))
    (ok true)
  )
)

;; Verify pharmacy (admin only)
(define-public (verify-pharmacy (pharmacy principal))
  (let ((pharmacy-data (unwrap! (map-get? pharmacies pharmacy) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set pharmacies pharmacy
      (merge pharmacy-data { is-verified: true }))
    (ok true)
  )
)

;; Add medication to catalog
(define-public (add-medication
    (medication-name (string-ascii 100))
    (ndc-code (string-ascii 20))
    (dosage-form (string-ascii 30))
    (strength (string-ascii 20)))
  (let
    (
      (pharmacy-data (unwrap! (map-get? pharmacies tx-sender) err-not-found))
      (medication-id (var-get total-medications))
    )
    (asserts! (get is-verified pharmacy-data) err-unauthorized)
    (map-set medications medication-id {
      medication-name: medication-name,
      ndc-code: ndc-code,
      dosage-form: dosage-form,
      strength: strength,
      added-at: block-height,
      added-by: tx-sender
    })
    (var-set total-medications (+ medication-id u1))
    (ok medication-id)
  )
)

;; Update inventory
(define-public (update-inventory
    (medication-id uint)
    (quantity uint)
    (reorder-level uint)
    (max-stock uint)
    (expiry-date uint))
  (let
    ((pharmacy-data (unwrap! (map-get? pharmacies tx-sender) err-not-found)))
    (asserts! (get is-verified pharmacy-data) err-unauthorized)
    (map-set inventory
      { pharmacy: tx-sender, medication-id: medication-id }
      {
        quantity: quantity,
        reorder-level: reorder-level,
        max-stock: max-stock,
        last-updated: block-height,
        expiry-date: expiry-date
      })
    ;; Check for shortage
    (if (< quantity reorder-level)
      (map-set shortage-alerts
        { pharmacy: tx-sender, medication-id: medication-id }
        {
          alert-level: (if (is-eq quantity u0) u3 u2),
          created-at: block-height,
          resolved: false,
          resolved-at: none
        })
      true)
    (ok true)
  )
)

;; Request transfer
(define-public (request-transfer
    (medication-id uint)
    (from-pharmacy principal)
    (quantity uint)
    (reason (string-ascii 100)))
  (let
    (
      (to-pharmacy-data (unwrap! (map-get? pharmacies tx-sender) err-not-found))
      (from-pharmacy-data (unwrap! (map-get? pharmacies from-pharmacy) err-not-found))
      (from-inventory (unwrap! (map-get? inventory { pharmacy: from-pharmacy, medication-id: medication-id }) err-not-found))
      (transfer-id (var-get total-transfers))
    )
    (asserts! (get is-verified to-pharmacy-data) err-unauthorized)
    (asserts! (get is-verified from-pharmacy-data) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-quantity)
    (asserts! (>= (get quantity from-inventory) quantity) err-insufficient-stock)
    (map-set transfer-requests transfer-id {
      medication-id: medication-id,
      from-pharmacy: from-pharmacy,
      to-pharmacy: tx-sender,
      quantity: quantity,
      requested-at: block-height,
      status: "pending",
      completed-at: none,
      reason: reason
    })
    (var-set total-transfers (+ transfer-id u1))
    (ok transfer-id)
  )
)

;; Approve and execute transfer
(define-public (approve-transfer (transfer-id uint))
  (let
    (
      (transfer (unwrap! (map-get? transfer-requests transfer-id) err-not-found))
      (from-inventory (unwrap! (map-get? inventory 
        { pharmacy: (get from-pharmacy transfer), medication-id: (get medication-id transfer) }) 
        err-not-found))
      (to-inventory-opt (map-get? inventory 
        { pharmacy: (get to-pharmacy transfer), medication-id: (get medication-id transfer) }))
      (from-pharmacy-data (unwrap! (map-get? pharmacies (get from-pharmacy transfer)) err-not-found))
      (to-pharmacy-data (unwrap! (map-get? pharmacies (get to-pharmacy transfer)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get from-pharmacy transfer)) err-unauthorized)
    (asserts! (is-eq (get status transfer) "pending") err-transfer-pending)
    (asserts! (>= (get quantity from-inventory) (get quantity transfer)) err-insufficient-stock)
    
    ;; Update from-pharmacy inventory
    (map-set inventory
      { pharmacy: (get from-pharmacy transfer), medication-id: (get medication-id transfer) }
      (merge from-inventory {
        quantity: (- (get quantity from-inventory) (get quantity transfer)),
        last-updated: block-height
      }))
    
    ;; Update to-pharmacy inventory
    (match to-inventory-opt
      existing-inv
        (map-set inventory
          { pharmacy: (get to-pharmacy transfer), medication-id: (get medication-id transfer) }
          (merge existing-inv {
            quantity: (+ (get quantity existing-inv) (get quantity transfer)),
            last-updated: block-height
          }))
      (map-set inventory
        { pharmacy: (get to-pharmacy transfer), medication-id: (get medication-id transfer) }
        {
          quantity: (get quantity transfer),
          reorder-level: u10,
          max-stock: u1000,
          last-updated: block-height,
          expiry-date: (+ block-height u50000)
        }))
    
    ;; Update transfer status
    (map-set transfer-requests transfer-id
      (merge transfer {
        status: "completed",
        completed-at: (some block-height)
      }))
    
    ;; Update pharmacy stats
    (map-set pharmacies (get from-pharmacy transfer)
      (merge from-pharmacy-data {
        total-transfers-sent: (+ (get total-transfers-sent from-pharmacy-data) u1)
      }))
    (map-set pharmacies (get to-pharmacy transfer)
      (merge to-pharmacy-data {
        total-transfers-received: (+ (get total-transfers-received to-pharmacy-data) u1)
      }))
    
    ;; Resolve shortage if applicable
    (match (map-get? shortage-alerts 
      { pharmacy: (get to-pharmacy transfer), medication-id: (get medication-id transfer) })
      alert
        (if (not (get resolved alert))
          (begin
            (map-set shortage-alerts
              { pharmacy: (get to-pharmacy transfer), medication-id: (get medication-id transfer) }
              (merge alert {
                resolved: true,
                resolved-at: (some block-height)
              }))
            (var-set total-shortages-resolved (+ (var-get total-shortages-resolved) u1))
            true)
          true)
      true)
    
    (ok true)
  )
)

;; Decline transfer
(define-public (decline-transfer (transfer-id uint))
  (let
    ((transfer (unwrap! (map-get? transfer-requests transfer-id) err-not-found)))
    (asserts! (is-eq tx-sender (get from-pharmacy transfer)) err-unauthorized)
    (asserts! (is-eq (get status transfer) "pending") err-transfer-pending)
    (map-set transfer-requests transfer-id
      (merge transfer { status: "declined" }))
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-pharmacy-info (pharmacy principal))
  (ok (map-get? pharmacies pharmacy)))

(define-read-only (get-medication-info (medication-id uint))
  (ok (map-get? medications medication-id)))

(define-read-only (get-inventory (pharmacy principal) (medication-id uint))
  (ok (map-get? inventory { pharmacy: pharmacy, medication-id: medication-id })))

(define-read-only (get-transfer (transfer-id uint))
  (ok (map-get? transfer-requests transfer-id)))

(define-read-only (get-shortage-alert (pharmacy principal) (medication-id uint))
  (ok (map-get? shortage-alerts { pharmacy: pharmacy, medication-id: medication-id })))

(define-read-only (get-network-stats (medication-id uint))
  (ok (map-get? medication-network-stats medication-id)))

(define-read-only (get-total-pharmacies)
  (ok (var-get total-pharmacies)))

(define-read-only (get-total-medications)
  (ok (var-get total-medications)))

(define-read-only (get-total-transfers)
  (ok (var-get total-transfers)))

(define-read-only (get-total-shortages-resolved)
  (ok (var-get total-shortages-resolved)))

(define-read-only (check-stock-availability (medication-id uint) (required-quantity uint))
  (ok true))

(define-read-only (has-shortage (pharmacy principal) (medication-id uint))
  (match (map-get? shortage-alerts { pharmacy: pharmacy, medication-id: medication-id })
    alert (ok (not (get resolved alert)))
    (ok false)))
