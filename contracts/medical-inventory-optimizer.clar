;; Medical Inventory Optimizer Contract
;; Tracks medical supplies, predicts demand, verifies authenticity, and manages expiration

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-expired (err u104))
(define-constant err-insufficient-stock (err u105))

;; Supply status
(define-constant status-in-transit u1)
(define-constant status-in-stock u2)
(define-constant status-allocated u3)
(define-constant status-dispensed u4)
(define-constant status-expired u5)

;; Order status
(define-constant order-pending u1)
(define-constant order-approved u2)
(define-constant order-shipped u3)
(define-constant order-received u4)
(define-constant order-cancelled u5)

;; Data Variables
(define-data-var supply-nonce uint u0)
(define-data-var order-nonce uint u0)
(define-data-var location-nonce uint u0)
(define-data-var alert-nonce uint u0)

;; Medical Supplies
(define-map supplies
  { supply-id: uint }
  {
    item-name: (string-ascii 100),
    manufacturer: principal,
    batch-number: (string-ascii 50),
    quantity: uint,
    unit-type: (string-ascii 20),
    manufacture-date: uint,
    expiration-date: uint,
    current-location: uint,
    status: uint,
    authenticated: bool,
    created-at: uint
  }
)

;; Locations (hospitals, pharmacies, warehouses)
(define-map locations
  { location-id: uint }
  {
    name: (string-ascii 100),
    location-type: (string-ascii 50),
    address: (string-ascii 200),
    manager: principal,
    total-supplies: uint,
    created-at: uint
  }
)

;; Inventory levels at each location
(define-map inventory
  { location-id: uint, item-name: (string-ascii 100) }
  {
    current-stock: uint,
    min-stock-level: uint,
    max-stock-level: uint,
    reorder-point: uint,
    last-updated: uint
  }
)

;; Purchase Orders
(define-map orders
  { order-id: uint }
  {
    location-id: uint,
    item-name: (string-ascii 100),
    supplier: principal,
    quantity: uint,
    unit-price: uint,
    total-cost: uint,
    status: uint,
    ordered-at: uint,
    expected-delivery: uint,
    received-at: (optional uint)
  }
)

;; Demand Predictions
(define-map demand-forecast
  { location-id: uint, item-name: (string-ascii 100), period: uint }
  {
    predicted-demand: uint,
    actual-demand: uint,
    accuracy: uint,
    updated-at: uint
  }
)

;; Stockout Alerts
(define-map alerts
  { alert-id: uint }
  {
    location-id: uint,
    item-name: (string-ascii 100),
    alert-type: (string-ascii 50),
    severity: uint,
    resolved: bool,
    created-at: uint,
    resolved-at: (optional uint)
  }
)

;; Supply Chain Events
(define-map supply-events
  { supply-id: uint, event-index: uint }
  {
    event-type: (string-ascii 50),
    location-id: uint,
    timestamp: uint,
    notes: (string-ascii 200)
  }
)

;; Read-only functions

(define-read-only (get-supply (supply-id uint))
  (map-get? supplies { supply-id: supply-id })
)

(define-read-only (get-location (location-id uint))
  (map-get? locations { location-id: location-id })
)

(define-read-only (get-inventory (location-id uint) (item-name (string-ascii 100)))
  (map-get? inventory { location-id: location-id, item-name: item-name })
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-demand-forecast (location-id uint) (item-name (string-ascii 100)) (period uint))
  (map-get? demand-forecast { location-id: location-id, item-name: item-name, period: period })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? alerts { alert-id: alert-id })
)

;; Public functions

;; Register location
(define-public (register-location
    (name (string-ascii 100))
    (location-type (string-ascii 50))
    (address (string-ascii 200))
  )
  (let
    (
      (new-location-id (+ (var-get location-nonce) u1))
    )
    (map-set locations
      { location-id: new-location-id }
      {
        name: name,
        location-type: location-type,
        address: address,
        manager: tx-sender,
        total-supplies: u0,
        created-at: block-height
      }
    )
    
    (var-set location-nonce new-location-id)
    (ok new-location-id)
  )
)

;; Add supply to chain
(define-public (add-supply
    (item-name (string-ascii 100))
    (batch-number (string-ascii 50))
    (quantity uint)
    (unit-type (string-ascii 20))
    (manufacture-date uint)
    (expiration-date uint)
    (location-id uint)
  )
  (let
    (
      (new-supply-id (+ (var-get supply-nonce) u1))
      (location (unwrap! (map-get? locations { location-id: location-id }) err-not-found))
    )
    (asserts! (> quantity u0) err-invalid-input)
    (asserts! (> expiration-date manufacture-date) err-invalid-input)
    (asserts! (> expiration-date block-height) err-expired)
    
    (map-set supplies
      { supply-id: new-supply-id }
      {
        item-name: item-name,
        manufacturer: tx-sender,
        batch-number: batch-number,
        quantity: quantity,
        unit-type: unit-type,
        manufacture-date: manufacture-date,
        expiration-date: expiration-date,
        current-location: location-id,
        status: status-in-stock,
        authenticated: false,
        created-at: block-height
      }
    )
    
    ;; Update inventory
    (let
      (
        (current-inv (default-to
          { current-stock: u0, min-stock-level: u10, max-stock-level: u1000, reorder-point: u50, last-updated: u0 }
          (map-get? inventory { location-id: location-id, item-name: item-name })))
      )
      (map-set inventory
        { location-id: location-id, item-name: item-name }
        (merge current-inv {
          current-stock: (+ (get current-stock current-inv) quantity),
          last-updated: block-height
        })
      )
    )
    
    (var-set supply-nonce new-supply-id)
    (ok new-supply-id)
  )
)

;; Authenticate supply
(define-public (authenticate-supply (supply-id uint))
  (let
    (
      (supply (unwrap! (map-get? supplies { supply-id: supply-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get manufacturer supply)) err-unauthorized)
    
    (map-set supplies
      { supply-id: supply-id }
      (merge supply { authenticated: true })
    )
    
    (ok true)
  )
)

;; Transfer supply
(define-public (transfer-supply
    (supply-id uint)
    (to-location-id uint)
    (event-notes (string-ascii 200))
  )
  (let
    (
      (supply (unwrap! (map-get? supplies { supply-id: supply-id }) err-not-found))
      (from-location (unwrap! (map-get? locations { location-id: (get current-location supply) }) err-not-found))
      (to-location (unwrap! (map-get? locations { location-id: to-location-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get manager from-location)) err-unauthorized)
    (asserts! (not (is-eq (get status supply) status-expired)) err-expired)
    
    ;; Update supply location
    (map-set supplies
      { supply-id: supply-id }
      (merge supply {
        current-location: to-location-id,
        status: status-in-transit
      })
    )
    
    ;; Update inventory levels
    (let
      (
        (from-inv (unwrap! (map-get? inventory 
          { location-id: (get current-location supply), item-name: (get item-name supply) }) err-not-found))
        (to-inv (default-to
          { current-stock: u0, min-stock-level: u10, max-stock-level: u1000, reorder-point: u50, last-updated: u0 }
          (map-get? inventory { location-id: to-location-id, item-name: (get item-name supply) })))
      )
      (map-set inventory
        { location-id: (get current-location supply), item-name: (get item-name supply) }
        (merge from-inv {
          current-stock: (- (get current-stock from-inv) (get quantity supply)),
          last-updated: block-height
        })
      )
      (map-set inventory
        { location-id: to-location-id, item-name: (get item-name supply) }
        (merge to-inv {
          current-stock: (+ (get current-stock to-inv) (get quantity supply)),
          last-updated: block-height
        })
      )
    )
    
    (ok true)
  )
)

;; Create purchase order
(define-public (create-order
    (location-id uint)
    (item-name (string-ascii 100))
    (supplier principal)
    (quantity uint)
    (unit-price uint)
    (expected-delivery uint)
  )
  (let
    (
      (location (unwrap! (map-get? locations { location-id: location-id }) err-not-found))
      (new-order-id (+ (var-get order-nonce) u1))
      (total-cost (* quantity unit-price))
    )
    (asserts! (is-eq tx-sender (get manager location)) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-input)
    
    (map-set orders
      { order-id: new-order-id }
      {
        location-id: location-id,
        item-name: item-name,
        supplier: supplier,
        quantity: quantity,
        unit-price: unit-price,
        total-cost: total-cost,
        status: order-pending,
        ordered-at: block-height,
        expected-delivery: expected-delivery,
        received-at: none
      }
    )
    
    (var-set order-nonce new-order-id)
    (ok new-order-id)
  )
)

;; Receive order
(define-public (receive-order (order-id uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (location (unwrap! (map-get? locations { location-id: (get location-id order) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get manager location)) err-unauthorized)
    (asserts! (is-eq (get status order) order-shipped) err-invalid-input)
    
    (map-set orders
      { order-id: order-id }
      (merge order {
        status: order-received,
        received-at: (some block-height)
      })
    )
    
    ;; Update inventory
    (let
      (
        (inv (default-to
          { current-stock: u0, min-stock-level: u10, max-stock-level: u1000, reorder-point: u50, last-updated: u0 }
          (map-get? inventory { location-id: (get location-id order), item-name: (get item-name order) })))
      )
      (map-set inventory
        { location-id: (get location-id order), item-name: (get item-name order) }
        (merge inv {
          current-stock: (+ (get current-stock inv) (get quantity order)),
          last-updated: block-height
        })
      )
    )
    
    (ok true)
  )
)

;; Set inventory thresholds
(define-public (set-inventory-thresholds
    (location-id uint)
    (item-name (string-ascii 100))
    (min-level uint)
    (max-level uint)
    (reorder-point uint)
  )
  (let
    (
      (location (unwrap! (map-get? locations { location-id: location-id }) err-not-found))
      (current-inv (default-to
        { current-stock: u0, min-stock-level: u10, max-stock-level: u1000, reorder-point: u50, last-updated: u0 }
        (map-get? inventory { location-id: location-id, item-name: item-name })))
    )
    (asserts! (is-eq tx-sender (get manager location)) err-unauthorized)
    (asserts! (< min-level reorder-point) err-invalid-input)
    (asserts! (< reorder-point max-level) err-invalid-input)
    
    (map-set inventory
      { location-id: location-id, item-name: item-name }
      (merge current-inv {
        min-stock-level: min-level,
        max-stock-level: max-level,
        reorder-point: reorder-point,
        last-updated: block-height
      })
    )
    
    (ok true)
  )
)

;; Create stockout alert
(define-public (create-alert
    (location-id uint)
    (item-name (string-ascii 100))
    (alert-type (string-ascii 50))
    (severity uint)
  )
  (let
    (
      (new-alert-id (+ (var-get alert-nonce) u1))
    )
    (map-set alerts
      { alert-id: new-alert-id }
      {
        location-id: location-id,
        item-name: item-name,
        alert-type: alert-type,
        severity: severity,
        resolved: false,
        created-at: block-height,
        resolved-at: none
      }
    )
    
    (var-set alert-nonce new-alert-id)
    (ok new-alert-id)
  )
)

;; Resolve alert
(define-public (resolve-alert (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? alerts { alert-id: alert-id }) err-not-found))
    )
    (map-set alerts
      { alert-id: alert-id }
      (merge alert {
        resolved: true,
        resolved-at: (some block-height)
      })
    )
    
    (ok true)
  )
)

;; Update demand forecast
(define-public (update-demand-forecast
    (location-id uint)
    (item-name (string-ascii 100))
    (period uint)
    (predicted-demand uint)
    (actual-demand uint)
  )
  (let
    (
      (accuracy (if (> predicted-demand u0)
                   (/ (* (if (>= predicted-demand actual-demand)
                            (- predicted-demand actual-demand)
                            (- actual-demand predicted-demand)) u100) predicted-demand)
                   u0))
    )
    (map-set demand-forecast
      { location-id: location-id, item-name: item-name, period: period }
      {
        predicted-demand: predicted-demand,
        actual-demand: actual-demand,
        accuracy: accuracy,
        updated-at: block-height
      }
    )
    
    (ok true)
  )
)

;; Mark supply as expired
(define-public (mark-expired (supply-id uint))
  (let
    (
      (supply (unwrap! (map-get? supplies { supply-id: supply-id }) err-not-found))
    )
    (asserts! (>= block-height (get expiration-date supply)) err-invalid-input)
    
    (map-set supplies
      { supply-id: supply-id }
      (merge supply { status: status-expired })
    )
    
    (ok true)
  )
)


;; title: medical-inventory-optimizer
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

