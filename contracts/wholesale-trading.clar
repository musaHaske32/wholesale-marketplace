;; Wholesale Marketplace - B2B Trading Platform
;; A smart contract for bulk pricing, credit terms management, and supplier relationship tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-credit (err u104))
(define-constant err-expired (err u105))

;; Data Variables
(define-data-var next-supplier-id uint u1)
(define-data-var next-retailer-id uint u1)
(define-data-var next-order-id uint u1)

;; Data Maps

;; Supplier information
(define-map suppliers
  { supplier-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    active: bool,
    total-sales: uint,
    rating: uint ;; 1-5 scale
  }
)

;; Retailer information with credit terms
(define-map retailers
  { retailer-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    credit-limit: uint,
    used-credit: uint,
    payment-terms: uint, ;; days
    active: bool
  }
)

;; Product catalog with bulk pricing
(define-map products
  { supplier-id: uint, product-id: uint }
  {
    name: (string-ascii 50),
    base-price: uint,
    bulk-price: uint, ;; price for orders >= bulk-threshold
    bulk-threshold: uint,
    available-quantity: uint,
    active: bool
  }
)

;; Purchase orders
(define-map orders
  { order-id: uint }
  {
    supplier-id: uint,
    retailer-id: uint,
    product-id: uint,
    quantity: uint,
    unit-price: uint,
    total-amount: uint,
    status: (string-ascii 20), ;; "pending", "confirmed", "shipped", "delivered", "paid"
    created-at: uint,
    payment-due: uint
  }
)

;; Supplier-Retailer relationships
(define-map business-relationships
  { supplier-id: uint, retailer-id: uint }
  {
    established-at: uint,
    total-orders: uint,
    total-volume: uint,
    credit-approved: bool,
    special-terms: bool
  }
)

;; Helper Maps
(define-map supplier-by-address principal uint)
(define-map retailer-by-address principal uint)

;; Public Functions

;; Register a new supplier
(define-public (register-supplier (name (string-ascii 50)))
  (let
    (
      (supplier-id (var-get next-supplier-id))
    )
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        address: tx-sender,
        name: name,
        active: true,
        total-sales: u0,
        rating: u5
      }
    )
    (map-set supplier-by-address tx-sender supplier-id)
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

;; Register a new retailer
(define-public (register-retailer (name (string-ascii 50)) (credit-limit uint) (payment-terms uint))
  (let
    (
      (retailer-id (var-get next-retailer-id))
    )
    (map-set retailers
      { retailer-id: retailer-id }
      {
        address: tx-sender,
        name: name,
        credit-limit: credit-limit,
        used-credit: u0,
        payment-terms: payment-terms,
        active: true
      }
    )
    (map-set retailer-by-address tx-sender retailer-id)
    (var-set next-retailer-id (+ retailer-id u1))
    (ok retailer-id)
  )
)

;; Add product to supplier catalog
(define-public (add-product (product-id uint) (name (string-ascii 50)) (base-price uint) 
                           (bulk-price uint) (bulk-threshold uint) (available-quantity uint))
  (let
    (
      (supplier-id (unwrap! (map-get? supplier-by-address tx-sender) err-unauthorized))
    )
    (asserts! (is-supplier-active supplier-id) err-unauthorized)
    (asserts! (> base-price u0) err-invalid-amount)
    (asserts! (> bulk-threshold u0) err-invalid-amount)
    
    (map-set products
      { supplier-id: supplier-id, product-id: product-id }
      {
        name: name,
        base-price: base-price,
        bulk-price: bulk-price,
        bulk-threshold: bulk-threshold,
        available-quantity: available-quantity,
        active: true
      }
    )
    (ok true)
  )
)

;; Create purchase order
(define-public (create-order (supplier-id uint) (product-id uint) (quantity uint))
  (let
    (
      (retailer-id (unwrap! (map-get? retailer-by-address tx-sender) err-unauthorized))
      (order-id (var-get next-order-id))
      (product (unwrap! (map-get? products { supplier-id: supplier-id, product-id: product-id }) err-not-found))
      (retailer (unwrap! (map-get? retailers { retailer-id: retailer-id }) err-not-found))
      (unit-price (if (>= quantity (get bulk-threshold product))
                     (get bulk-price product)
                     (get base-price product)))
      (total-amount (* quantity unit-price))
      (payment-due (+ stacks-block-height (get payment-terms retailer)))
    )
    (asserts! (get active product) err-not-found)
    (asserts! (get active retailer) err-unauthorized)
    (asserts! (>= (get available-quantity product) quantity) err-invalid-amount)
    (asserts! (>= (- (get credit-limit retailer) (get used-credit retailer)) total-amount) err-insufficient-credit)
    
    ;; Create order
    (map-set orders
      { order-id: order-id }
      {
        supplier-id: supplier-id,
        retailer-id: retailer-id,
        product-id: product-id,
        quantity: quantity,
        unit-price: unit-price,
        total-amount: total-amount,
        status: "pending",
        created-at: stacks-block-height,
        payment-due: payment-due
      }
    )
    
    ;; Update retailer's used credit
    (map-set retailers
      { retailer-id: retailer-id }
      (merge retailer { used-credit: (+ (get used-credit retailer) total-amount) })
    )
    
    ;; Update product availability
    (map-set products
      { supplier-id: supplier-id, product-id: product-id }
      (merge product { available-quantity: (- (get available-quantity product) quantity) })
    )
    
    ;; Update business relationship
    (update-business-relationship supplier-id retailer-id total-amount)
    
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

;; Confirm order (supplier only)
(define-public (confirm-order (order-id uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (supplier-id (unwrap! (map-get? supplier-by-address tx-sender) err-unauthorized))
    )
    (asserts! (is-eq (get supplier-id order) supplier-id) err-unauthorized)
    (asserts! (is-eq (get status order) "pending") err-unauthorized)
    
    (map-set orders
      { order-id: order-id }
      (merge order { status: "confirmed" })
    )
    (ok true)
  )
)

;; Update order status (supplier only)
(define-public (update-order-status (order-id uint) (new-status (string-ascii 20)))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (supplier-id (unwrap! (map-get? supplier-by-address tx-sender) err-unauthorized))
    )
    (asserts! (is-eq (get supplier-id order) supplier-id) err-unauthorized)
    
    (map-set orders
      { order-id: order-id }
      (merge order { status: new-status })
    )
    
    ;; If payment completed, update supplier sales and free up retailer credit
    (if (is-eq new-status "paid")
      (begin
        (update-supplier-sales (get supplier-id order) (get total-amount order))
        (release-retailer-credit (get retailer-id order) (get total-amount order))
      )
      true
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-retailer (retailer-id uint))
  (map-get? retailers { retailer-id: retailer-id })
)

(define-read-only (get-product (supplier-id uint) (product-id uint))
  (map-get? products { supplier-id: supplier-id, product-id: product-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-business-relationship (supplier-id uint) (retailer-id uint))
  (map-get? business-relationships { supplier-id: supplier-id, retailer-id: retailer-id })
)

(define-read-only (get-supplier-id-by-address (address principal))
  (map-get? supplier-by-address address)
)

(define-read-only (get-retailer-id-by-address (address principal))
  (map-get? retailer-by-address address)
)

;; Get pricing for quantity
(define-read-only (get-price-for-quantity (supplier-id uint) (product-id uint) (quantity uint))
  (match (map-get? products { supplier-id: supplier-id, product-id: product-id })
    product
    (if (>= quantity (get bulk-threshold product))
      (ok { unit-price: (get bulk-price product), total: (* quantity (get bulk-price product)) })
      (ok { unit-price: (get base-price product), total: (* quantity (get base-price product)) })
    )
    err-not-found
  )
)

;; Private functions

(define-private (is-supplier-active (supplier-id uint))
  (match (map-get? suppliers { supplier-id: supplier-id })
    supplier (get active supplier)
    false
  )
)

(define-private (update-business-relationship (supplier-id uint) (retailer-id uint) (order-amount uint))
  (let
    (
      (existing (map-get? business-relationships { supplier-id: supplier-id, retailer-id: retailer-id }))
    )
    (match existing
      relationship
      (map-set business-relationships
        { supplier-id: supplier-id, retailer-id: retailer-id }
        (merge relationship {
          total-orders: (+ (get total-orders relationship) u1),
          total-volume: (+ (get total-volume relationship) order-amount)
        })
      )
      (map-set business-relationships
        { supplier-id: supplier-id, retailer-id: retailer-id }
        {
          established-at: stacks-block-height,
          total-orders: u1,
          total-volume: order-amount,
          credit-approved: false,
          special-terms: false
        }
      )
    )
  )
)

(define-private (update-supplier-sales (supplier-id uint) (amount uint))
  (match (map-get? suppliers { supplier-id: supplier-id })
    supplier
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { total-sales: (+ (get total-sales supplier) amount) })
    )
    false
  )
)

(define-private (release-retailer-credit (retailer-id uint) (amount uint))
  (match (map-get? retailers { retailer-id: retailer-id })
    retailer
    (map-set retailers
      { retailer-id: retailer-id }
      (merge retailer { used-credit: (- (get used-credit retailer) amount) })
    )
    false
  )
)
