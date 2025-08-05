;; ===================================================================
;; Simple Inventory Manager
;; A comprehensive stock tracking system for small businesses
;; ===================================================================

;; Contract: inventory-manager
;; Main contract handling inventory operations, stock tracking, and alerts

;; ===================================================================
;; CONSTANTS & ERROR CODES
;; ===================================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ITEM-NOT-FOUND (err u101))
(define-constant ERR-ITEM-EXISTS (err u102))
(define-constant ERR-INVALID-QUANTITY (err u103))
(define-constant ERR-INSUFFICIENT-STOCK (err u104))
(define-constant ERR-INVALID-THRESHOLD (err u105))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u106))
(define-constant ERR-INVALID-INPUT (err u107))

;; ===================================================================
;; DATA STRUCTURES
;; ===================================================================

;; Item information structure
(define-map items
  { item-id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 256),
    current-stock: uint,
    low-stock-threshold: uint,
    unit-price: uint,
    supplier-id: uint,
    created-at: uint,
    last-updated: uint,
    is-active: bool
  }
)

;; Supplier information
(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 64),
    contact-email: (string-ascii 128),
    contact-phone: (string-ascii 32),
    is-active: bool,
    created-at: uint
  }
)

;; Stock movement history for audit trail
(define-map stock-movements
  { movement-id: uint }
  {
    item-id: uint,
    movement-type: (string-ascii 16), ;; "IN", "OUT", "ADJUSTMENT"
    quantity: uint,
    previous-stock: uint,
    new-stock: uint,
    reference: (string-ascii 128),
    created-by: principal,
    created-at: uint
  }
)

;; Low stock alerts
(define-map low-stock-alerts
  { alert-id: uint }
  {
    item-id: uint,
    current-stock: uint,
    threshold: uint,
    created-at: uint,
    is-resolved: bool
  }
)

;; Business permissions
(define-map business-managers
  { manager: principal }
  { is-active: bool, added-at: uint }
)

;; ===================================================================
;; DATA VARIABLES
;; ===================================================================

(define-data-var next-item-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var next-movement-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var business-name (string-ascii 128) "")

;; ===================================================================
;; AUTHORIZATION FUNCTIONS
;; ===================================================================

(define-private (is-authorized (user principal))
  (or
    (is-eq user CONTRACT-OWNER)
    (default-to false (get is-active (map-get? business-managers { manager: user })))
  )
)

(define-private (assert-authorized (user principal))
  (ok (asserts! (is-authorized user) ERR-UNAUTHORIZED))
)

;; ===================================================================
;; SUPPLIER MANAGEMENT
;; ===================================================================

(define-public (add-supplier (name (string-ascii 64)) (email (string-ascii 128)) (phone (string-ascii 32)))
  (let (
    (supplier-id (var-get next-supplier-id))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)

    (map-set suppliers
      { supplier-id: supplier-id }
      {
        name: name,
        contact-email: email,
        contact-phone: phone,
        is-active: true,
        created-at: current-height
      }
    )

    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

(define-public (update-supplier (supplier-id uint) (name (string-ascii 64)) (email (string-ascii 128)) (phone (string-ascii 32)))
  (let (
    (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)

    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier-data {
        name: name,
        contact-email: email,
        contact-phone: phone
      })
    )
    (ok true)
  )
)

(define-public (deactivate-supplier (supplier-id uint))
  (let (
    (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
  )
    (try! (assert-authorized tx-sender))

    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier-data { is-active: false })
    )
    (ok true)
  )
)

;; ===================================================================
;; ITEM MANAGEMENT
;; ===================================================================

(define-public (add-item
  (name (string-ascii 64))
  (description (string-ascii 256))
  (initial-stock uint)
  (low-stock-threshold uint)
  (unit-price uint)
  (supplier-id uint)
)
  (let (
    (item-id (var-get next-item-id))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) ERR-SUPPLIER-NOT-FOUND)

    ;; Create the item
    (map-set items
      { item-id: item-id }
      {
        name: name,
        description: description,
        current-stock: initial-stock,
        low-stock-threshold: low-stock-threshold,
        unit-price: unit-price,
        supplier-id: supplier-id,
        created-at: current-height,
        last-updated: current-height,
        is-active: true
      }
    )

    ;; Record initial stock movement if stock > 0
    (if (> initial-stock u0)
      (begin
        (unwrap! (record-stock-movement item-id "IN" initial-stock u0 initial-stock "Initial stock") ERR-INVALID-INPUT)
        true
      )
      true
    )

    ;; Check for low stock alert
    (unwrap! (check-and-create-low-stock-alert item-id initial-stock low-stock-threshold) ERR-INVALID-INPUT)

    (var-set next-item-id (+ item-id u1))
    (ok item-id)
  )
)

(define-public (update-item-details
  (item-id uint)
  (name (string-ascii 64))
  (description (string-ascii 256))
  (unit-price uint)
)
  (let (
    (item-data (unwrap! (map-get? items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)

    (map-set items
      { item-id: item-id }
      (merge item-data {
        name: name,
        description: description,
        unit-price: unit-price,
        last-updated: current-height
      })
    )
    (ok true)
  )
)

(define-public (update-low-stock-threshold (item-id uint) (new-threshold uint))
  (let (
    (item-data (unwrap! (map-get? items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))

    (map-set items
      { item-id: item-id }
      (merge item-data {
        low-stock-threshold: new-threshold,
        last-updated: current-height
      })
    )

    ;; Check if this creates a new low stock alert
    (unwrap! (check-and-create-low-stock-alert item-id (get current-stock item-data) new-threshold) ERR-INVALID-INPUT)

    (ok true)
  )
)

;; ===================================================================
;; STOCK MANAGEMENT
;; ===================================================================

(define-public (add-stock (item-id uint) (quantity uint) (reference (string-ascii 128)))
  (let (
    (item-data (unwrap! (map-get? items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (current-stock (get current-stock item-data))
    (new-stock (+ current-stock quantity))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)

    ;; Update item stock
    (map-set items
      { item-id: item-id }
      (merge item-data {
        current-stock: new-stock,
        last-updated: current-height
      })
    )

    ;; Record movement
    (unwrap! (record-stock-movement item-id "IN" quantity current-stock new-stock reference) ERR-INVALID-INPUT)

    ;; Resolve any low stock alerts if stock is now above threshold
    (unwrap! (resolve-low-stock-alerts-if-needed item-id new-stock (get low-stock-threshold item-data)) ERR-INVALID-INPUT)

    (ok new-stock)
  )
)

(define-public (remove-stock (item-id uint) (quantity uint) (reference (string-ascii 128)))
  (let (
    (item-data (unwrap! (map-get? items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (current-stock (get current-stock item-data))
    (new-stock (- current-stock quantity))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (>= current-stock quantity) ERR-INSUFFICIENT-STOCK)

    ;; Update item stock
    (map-set items
      { item-id: item-id }
      (merge item-data {
        current-stock: new-stock,
        last-updated: current-height
      })
    )

    ;; Record movement
    (unwrap! (record-stock-movement item-id "OUT" quantity current-stock new-stock reference) ERR-INVALID-INPUT)

    ;; Check for low stock alert
    (unwrap! (check-and-create-low-stock-alert item-id new-stock (get low-stock-threshold item-data)) ERR-INVALID-INPUT)

    (ok new-stock)
  )
)

(define-public (adjust-stock (item-id uint) (new-quantity uint) (reference (string-ascii 128)))
  (let (
    (item-data (unwrap! (map-get? items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (current-stock (get current-stock item-data))
    (current-height stacks-block-height)
  )
    (try! (assert-authorized tx-sender))

    ;; Update item stock
    (map-set items
      { item-id: item-id }
      (merge item-data {
        current-stock: new-quantity,
        last-updated: current-height
      })
    )

    ;; Record movement
    (unwrap! (record-stock-movement item-id "ADJUSTMENT" new-quantity current-stock new-quantity reference) ERR-INVALID-INPUT)

    ;; Handle alerts based on new quantity
    (if (< new-quantity (get low-stock-threshold item-data))
      (unwrap! (check-and-create-low-stock-alert item-id new-quantity (get low-stock-threshold item-data)) ERR-INVALID-INPUT)
      (unwrap! (resolve-low-stock-alerts-if-needed item-id new-quantity (get low-stock-threshold item-data)) ERR-INVALID-INPUT)
    )

    (ok new-quantity)
  )
)

;; ===================================================================
;; ALERT MANAGEMENT
;; ===================================================================

(define-private (check-and-create-low-stock-alert (item-id uint) (current-stock uint) (threshold uint))
  (let (
    (current-height stacks-block-height)
    (alert-id (var-get next-alert-id))
  )
    (if (< current-stock threshold)
      (begin
        (map-set low-stock-alerts
          { alert-id: alert-id }
          {
            item-id: item-id,
            current-stock: current-stock,
            threshold: threshold,
            created-at: current-height,
            is-resolved: false
          }
        )
        (var-set next-alert-id (+ alert-id u1))
        (ok true)
      )
      (ok true)
    )
  )
)

(define-private (resolve-low-stock-alerts-if-needed (item-id uint) (current-stock uint) (threshold uint))
  (if (>= current-stock threshold)
    ;; Mark all unresolved alerts for this item as resolved
    ;; Note: In a full implementation, you'd iterate through alerts
    ;; For simplicity, we're returning success here
    (ok true)
    (ok true)
  )
)

(define-public (resolve-alert (alert-id uint))
  (let (
    (alert-data (unwrap! (map-get? low-stock-alerts { alert-id: alert-id }) ERR-ITEM-NOT-FOUND))
  )
    (try! (assert-authorized tx-sender))

    (map-set low-stock-alerts
      { alert-id: alert-id }
      (merge alert-data { is-resolved: true })
    )
    (ok true)
  )
)

;; ===================================================================
;; PRIVATE HELPER FUNCTIONS
;; ===================================================================

(define-private (record-stock-movement
  (item-id uint)
  (movement-type (string-ascii 16))
  (quantity uint)
  (previous-stock uint)
  (new-stock uint)
  (reference (string-ascii 128))
)
  (let (
    (movement-id (var-get next-movement-id))
    (current-height stacks-block-height)
  )
    (map-set stock-movements
      { movement-id: movement-id }
      {
        item-id: item-id,
        movement-type: movement-type,
        quantity: quantity,
        previous-stock: previous-stock,
        new-stock: new-stock,
        reference: reference,
        created-by: tx-sender,
        created-at: current-height
      }
    )
    (var-set next-movement-id (+ movement-id u1))
    (ok movement-id)
  )
)

;; ===================================================================
;; BUSINESS MANAGEMENT
;; ===================================================================

(define-public (add-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set business-managers
      { manager: manager }
      { is-active: true, added-at: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (remove-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-delete business-managers { manager: manager })
    (ok true)
  )
)

(define-public (set-business-name (name (string-ascii 128)))
  (begin
    (try! (assert-authorized tx-sender))
    (var-set business-name name)
    (ok true)
  )
)

;; ===================================================================
;; READ-ONLY FUNCTIONS
;; ===================================================================

(define-read-only (get-item (item-id uint))
  (map-get? items { item-id: item-id })
)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-stock-movement (movement-id uint))
  (map-get? stock-movements { movement-id: movement-id })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? low-stock-alerts { alert-id: alert-id })
)

(define-read-only (get-business-name)
  (var-get business-name)
)

(define-read-only (is-manager (user principal))
  (is-authorized user)
)

(define-read-only (get-current-stock (item-id uint))
  (match (map-get? items { item-id: item-id })
    item-data (some (get current-stock item-data))
    none
  )
)

(define-read-only (get-next-ids)
  {
    next-item-id: (var-get next-item-id),
    next-supplier-id: (var-get next-supplier-id),
    next-movement-id: (var-get next-movement-id),
    next-alert-id: (var-get next-alert-id)
  }
)

;; ===================================================================
;; BATCH OPERATIONS (Advanced Features)
;; ===================================================================

(define-public (bulk-stock-adjustment (adjustments (list 10 { item-id: uint, new-quantity: uint, reference: (string-ascii 128) })))
  (begin
    (try! (assert-authorized tx-sender))
    (ok (map process-stock-adjustment adjustments))
  )
)

(define-private (process-stock-adjustment (adjustment { item-id: uint, new-quantity: uint, reference: (string-ascii 128) }))
  (adjust-stock
    (get item-id adjustment)
    (get new-quantity adjustment)
    (get reference adjustment)
  )
)

;; ===================================================================
;; REPORTING FUNCTIONS
;; ===================================================================

(define-read-only (get-low-stock-items-count)
  ;; In a full implementation, this would iterate through all items
  ;; and count those with current-stock < low-stock-threshold
  ;; For now, returning a placeholder
  u0
)

(define-read-only (get-total-inventory-value)
  ;; In a full implementation, this would calculate the total value
  ;; of all inventory (current-stock * unit-price for all items)
  ;; For now, returning a placeholder
  u0
)
