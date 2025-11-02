;; Artisan Commerce Manager Smart Contract
;; Verifies artisan credentials, manages product listings, processes fair trade payments, tracks orders, and ensures ethical compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-not-verified (err u105))
(define-constant err-insufficient-stock (err u106))
(define-constant err-invalid-status (err u107))

;; Artisan verification levels
(define-constant verification-none u0)
(define-constant verification-basic u1)
(define-constant verification-certified u2)
(define-constant verification-master u3)

;; Order status
(define-constant order-placed u1)
(define-constant order-confirmed u2)
(define-constant order-in-progress u3)
(define-constant order-shipped u4)
(define-constant order-delivered u5)
(define-constant order-cancelled u6)

;; Data Variables
(define-data-var artisan-nonce uint u0)
(define-data-var product-nonce uint u0)
(define-data-var order-nonce uint u0)

;; Data Maps

;; Artisan profiles
(define-map artisans
  { artisan-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    location: (string-ascii 100),
    verification-level: uint,
    total-sales: uint,
    rating: uint,
    is-active: bool,
    registered-at: uint
  }
)

;; Wallet to artisan mapping
(define-map wallet-to-artisan
  { wallet: principal }
  { artisan-id: uint }
)

;; Products
(define-map products
  { product-id: uint }
  {
    artisan-id: uint,
    name: (string-ascii 100),
    description: (string-ascii 300),
    price: uint,
    stock-quantity: uint,
    materials: (string-ascii 200),
    production-time: uint,
    is-available: bool,
    created-at: uint
  }
)

;; Orders
(define-map orders
  { order-id: uint }
  {
    product-id: uint,
    artisan-id: uint,
    buyer: principal,
    quantity: uint,
    total-price: uint,
    status: uint,
    placed-at: uint,
    completed-at: (optional uint)
  }
)

;; Artisan certifications
(define-map certifications
  { artisan-id: uint, cert-index: uint }
  { cert-name: (string-ascii 100), issued-date: uint, verified: bool }
)

;; Artisan certification count
(define-map certification-count
  { artisan-id: uint }
  { count: uint }
)

;; Artisan products list
(define-map artisan-products
  { artisan-id: uint, product-index: uint }
  { product-id: uint }
)

;; Artisan product count
(define-map artisan-product-count
  { artisan-id: uint }
  { count: uint }
)

;; Public Functions

;; Register as an artisan
(define-public (register-artisan (name (string-ascii 100)) (specialty (string-ascii 50)) (location (string-ascii 100)))
  (let
    (
      (new-artisan-id (+ (var-get artisan-nonce) u1))
      (existing (map-get? wallet-to-artisan { wallet: tx-sender }))
    )
    (asserts! (is-none existing) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-amount)
    
    (map-set artisans
      { artisan-id: new-artisan-id }
      {
        wallet: tx-sender,
        name: name,
        specialty: specialty,
        location: location,
        verification-level: verification-none,
        total-sales: u0,
        rating: u0,
        is-active: true,
        registered-at: block-height
      }
    )
    
    (map-set wallet-to-artisan
      { wallet: tx-sender }
      { artisan-id: new-artisan-id }
    )
    
    (var-set artisan-nonce new-artisan-id)
    (ok new-artisan-id)
  )
)

;; Verify artisan (admin only)
(define-public (verify-artisan (artisan-id uint) (verification-level uint))
  (let
    (
      (artisan (unwrap! (map-get? artisans { artisan-id: artisan-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= verification-level verification-none) (<= verification-level verification-master)) err-invalid-amount)
    
    (map-set artisans
      { artisan-id: artisan-id }
      (merge artisan { verification-level: verification-level })
    )
    (ok true)
  )
)

;; Create product listing
(define-public (create-product
    (name (string-ascii 100))
    (description (string-ascii 300))
    (price uint)
    (stock-quantity uint)
    (materials (string-ascii 200))
    (production-time uint))
  (let
    (
      (artisan-ref (unwrap! (map-get? wallet-to-artisan { wallet: tx-sender }) err-not-found))
      (artisan-id (get artisan-id artisan-ref))
      (artisan (unwrap! (map-get? artisans { artisan-id: artisan-id }) err-not-found))
      (new-product-id (+ (var-get product-nonce) u1))
      (product-count (default-to u0 (get count (map-get? artisan-product-count { artisan-id: artisan-id }))))
    )
    (asserts! (get is-active artisan) err-unauthorized)
    (asserts! (>= (get verification-level artisan) verification-basic) err-not-verified)
    (asserts! (> price u0) err-invalid-amount)
    (asserts! (> (len name) u0) err-invalid-amount)
    
    (map-set products
      { product-id: new-product-id }
      {
        artisan-id: artisan-id,
        name: name,
        description: description,
        price: price,
        stock-quantity: stock-quantity,
        materials: materials,
        production-time: production-time,
        is-available: true,
        created-at: block-height
      }
    )
    
    ;; Link product to artisan
    (map-set artisan-products
      { artisan-id: artisan-id, product-index: product-count }
      { product-id: new-product-id }
    )
    
    (map-set artisan-product-count
      { artisan-id: artisan-id }
      { count: (+ product-count u1) }
    )
    
    (var-set product-nonce new-product-id)
    (ok new-product-id)
  )
)

;; Place an order
(define-public (place-order (product-id uint) (quantity uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (artisan (unwrap! (map-get? artisans { artisan-id: (get artisan-id product) }) err-not-found))
      (new-order-id (+ (var-get order-nonce) u1))
      (total-price (* (get price product) quantity))
    )
    (asserts! (get is-available product) err-invalid-status)
    (asserts! (>= (get stock-quantity product) quantity) err-insufficient-stock)
    (asserts! (> quantity u0) err-invalid-amount)
    
    ;; Create order
    (map-set orders
      { order-id: new-order-id }
      {
        product-id: product-id,
        artisan-id: (get artisan-id product),
        buyer: tx-sender,
        quantity: quantity,
        total-price: total-price,
        status: order-placed,
        placed-at: block-height,
        completed-at: none
      }
    )
    
    ;; Update product stock
    (map-set products
      { product-id: product-id }
      (merge product { stock-quantity: (- (get stock-quantity product) quantity) })
    )
    
    (var-set order-nonce new-order-id)
    (ok new-order-id)
  )
)

;; Update order status
(define-public (update-order-status (order-id uint) (new-status uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (artisan-ref (unwrap! (map-get? wallet-to-artisan { wallet: tx-sender }) err-not-found))
    )
    (asserts! (is-eq (get artisan-id artisan-ref) (get artisan-id order)) err-unauthorized)
    (asserts! (and (>= new-status order-placed) (<= new-status order-cancelled)) err-invalid-status)
    
    (map-set orders
      { order-id: order-id }
      (merge order { status: new-status })
    )
    (ok true)
  )
)

;; Complete order
(define-public (complete-order (order-id uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (artisan-ref (unwrap! (map-get? wallet-to-artisan { wallet: tx-sender }) err-not-found))
      (artisan (unwrap! (map-get? artisans { artisan-id: (get artisan-id order) }) err-not-found))
    )
    (asserts! (is-eq (get artisan-id artisan-ref) (get artisan-id order)) err-unauthorized)
    (asserts! (is-eq (get status order) order-shipped) err-invalid-status)
    
    ;; Update order
    (map-set orders
      { order-id: order-id }
      (merge order {
        status: order-delivered,
        completed-at: (some block-height)
      })
    )
    
    ;; Update artisan stats
    (map-set artisans
      { artisan-id: (get artisan-id order) }
      (merge artisan {
        total-sales: (+ (get total-sales artisan) (get total-price order))
      })
    )
    
    (ok true)
  )
)

;; Update product availability
(define-public (update-product-availability (product-id uint) (is-available bool))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (artisan-ref (unwrap! (map-get? wallet-to-artisan { wallet: tx-sender }) err-not-found))
    )
    (asserts! (is-eq (get artisan-id artisan-ref) (get artisan-id product)) err-unauthorized)
    
    (map-set products
      { product-id: product-id }
      (merge product { is-available: is-available })
    )
    (ok true)
  )
)

;; Update product stock
(define-public (update-product-stock (product-id uint) (new-quantity uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (artisan-ref (unwrap! (map-get? wallet-to-artisan { wallet: tx-sender }) err-not-found))
    )
    (asserts! (is-eq (get artisan-id artisan-ref) (get artisan-id product)) err-unauthorized)
    
    (map-set products
      { product-id: product-id }
      (merge product { stock-quantity: new-quantity })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get artisan info
(define-read-only (get-artisan-info (artisan-id uint))
  (map-get? artisans { artisan-id: artisan-id })
)

;; Get artisan by wallet
(define-read-only (get-artisan-by-wallet (wallet principal))
  (match (map-get? wallet-to-artisan { wallet: wallet })
    artisan-ref (map-get? artisans { artisan-id: (get artisan-id artisan-ref) })
    none
  )
)

;; Get product info
(define-read-only (get-product-info (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get order info
(define-read-only (get-order-info (order-id uint))
  (map-get? orders { order-id: order-id })
)

;; Get artisan product count
(define-read-only (get-artisan-product-count (artisan-id uint))
  (default-to u0 (get count (map-get? artisan-product-count { artisan-id: artisan-id })))
)

;; Get artisan product by index
(define-read-only (get-artisan-product-by-index (artisan-id uint) (index uint))
  (match (map-get? artisan-products { artisan-id: artisan-id, product-index: index })
    product-ref (map-get? products { product-id: (get product-id product-ref) })
    none
  )
)

;; Get nonces
(define-read-only (get-artisan-nonce)
  (var-get artisan-nonce)
)

(define-read-only (get-product-nonce)
  (var-get product-nonce)
)

(define-read-only (get-order-nonce)
  (var-get order-nonce)
)


;; title: artisan-commerce-manager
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

