;; Artisan Craft Supply Chain Smart Contract
;; A blockchain-based platform for tracking handmade goods from material sourcing to final sale
;; Features: material sourcing, production tracking, quality verification, and fair trade certification

;; ===== CONSTANTS =====
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

;; Status constants
(define-constant status-pending u0)
(define-constant status-verified u1)
(define-constant status-in-production u2)
(define-constant status-quality-checked u3)
(define-constant status-completed u4)
(define-constant status-rejected u5)

;; ===== DATA VARIABLES =====
(define-data-var next-material-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var next-certification-id uint u1)

;; ===== DATA MAPS =====

;; Material tracking - from sourcing to verification
(define-map materials
  { material-id: uint }
  {
    supplier: principal,
    material-type: (string-ascii 100),
    origin: (string-ascii 100),
    quantity: uint,
    unit-price: uint,
    sourcing-date: uint,
    verification-status: uint,
    verified-by: (optional principal),
    verification-date: (optional uint),
    fair-trade-certified: bool,
    sustainability-score: uint
  }
)

;; Product tracking - from creation to completion
(define-map products
  { product-id: uint }
  {
    artisan: principal,
    product-name: (string-ascii 100),
    description: (string-ascii 500),
    category: (string-ascii 50),
    materials-used: (list 10 uint),
    production-start: uint,
    production-end: (optional uint),
    status: uint,
    quality-score: (optional uint),
    inspector: (optional principal),
    final-price: (optional uint)
  }
)

;; Quality verification records
(define-map quality-checks
  { product-id: uint }
  {
    inspector: principal,
    check-date: uint,
    craftsmanship-score: uint,
    material-quality-score: uint,
    overall-score: uint,
    notes: (string-ascii 500),
    passed: bool
  }
)

;; Fair trade certifications
(define-map certifications
  { certification-id: uint }
  {
    entity: principal,
    entity-type: (string-ascii 20), ;; "supplier" or "artisan"
    certification-type: (string-ascii 50),
    issued-date: uint,
    expiry-date: uint,
    certifying-body: principal,
    status: uint
  }
)

;; Authorized verifiers and inspectors
(define-map authorized-verifiers
  { verifier: principal }
  { authorized: bool, role: (string-ascii 20) }
)

;; ===== AUTHORIZATION FUNCTIONS =====

(define-public (authorize-verifier (verifier principal) (role (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers { verifier: verifier } { authorized: true, role: role })
    (ok true)
  )
)

(define-public (revoke-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers { verifier: verifier } { authorized: false, role: "" })
    (ok true)
  )
)

;; ===== MATERIAL SOURCING FUNCTIONS =====

(define-public (add-material
  (supplier principal)
  (material-type (string-ascii 100))
  (origin (string-ascii 100))
  (quantity uint)
  (unit-price uint)
  (fair-trade-certified bool)
  (sustainability-score uint)
)
  (let
    (
      (material-id (var-get next-material-id))
    )
    (map-set materials
      { material-id: material-id }
      {
        supplier: supplier,
        material-type: material-type,
        origin: origin,
        quantity: quantity,
        unit-price: unit-price,
        sourcing-date: stacks-block-height,
        verification-status: status-pending,
        verified-by: none,
        verification-date: none,
        fair-trade-certified: fair-trade-certified,
        sustainability-score: sustainability-score
      }
    )
    (var-set next-material-id (+ material-id u1))
    (ok material-id)
  )
)

(define-public (verify-material (material-id uint))
  (let
    (
      (material-data (unwrap! (map-get? materials { material-id: material-id }) err-not-found))
      (verifier-data (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
    )
    (asserts! (get authorized verifier-data) err-unauthorized)
    (map-set materials
      { material-id: material-id }
      (merge material-data {
        verification-status: status-verified,
        verified-by: (some tx-sender),
        verification-date: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

;; ===== PRODUCTION TRACKING FUNCTIONS =====

(define-public (start-production
  (artisan principal)
  (product-name (string-ascii 100))
  (description (string-ascii 500))
  (category (string-ascii 50))
  (materials-used (list 10 uint))
)
  (let
    (
      (product-id (var-get next-product-id))
    )
    ;; Verify all materials are verified and available
    (asserts! (fold check-material-verified materials-used true) err-invalid-status)
    
    (map-set products
      { product-id: product-id }
      {
        artisan: artisan,
        product-name: product-name,
        description: description,
        category: category,
        materials-used: materials-used,
        production-start: stacks-block-height,
        production-end: none,
        status: status-in-production,
        quality-score: none,
        inspector: none,
        final-price: none
      }
    )
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

(define-public (complete-production (product-id uint))
  (let
    (
      (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
    )
    (asserts! (is-eq (get artisan product-data) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status product-data) status-in-production) err-invalid-status)
    
    (map-set products
      { product-id: product-id }
      (merge product-data {
        production-end: (some stacks-block-height),
        status: status-quality-checked
      })
    )
    (ok true)
  )
)

;; ===== QUALITY VERIFICATION FUNCTIONS =====

(define-public (conduct-quality-check
  (product-id uint)
  (craftsmanship-score uint)
  (material-quality-score uint)
  (notes (string-ascii 500))
)
  (let
    (
      (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (verifier-data (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
      (overall-score (/ (+ craftsmanship-score material-quality-score) u2))
      (passed (>= overall-score u70))
    )
    (asserts! (get authorized verifier-data) err-unauthorized)
    (asserts! (is-eq (get status product-data) status-quality-checked) err-invalid-status)
    
    ;; Record quality check
    (map-set quality-checks
      { product-id: product-id }
      {
        inspector: tx-sender,
        check-date: stacks-block-height,
        craftsmanship-score: craftsmanship-score,
        material-quality-score: material-quality-score,
        overall-score: overall-score,
        notes: notes,
        passed: passed
      }
    )
    
    ;; Update product status
    (map-set products
      { product-id: product-id }
      (merge product-data {
        status: (if passed status-completed status-rejected),
        quality-score: (some overall-score),
        inspector: (some tx-sender)
      })
    )
    
    (ok passed)
  )
)

;; ===== CERTIFICATION FUNCTIONS =====

(define-public (issue-certification
  (entity principal)
  (entity-type (string-ascii 20))
  (certification-type (string-ascii 50))
  (expiry-date uint)
)
  (let
    (
      (certification-id (var-get next-certification-id))
      (verifier-data (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
    )
    (asserts! (get authorized verifier-data) err-unauthorized)
    
    (map-set certifications
      { certification-id: certification-id }
      {
        entity: entity,
        entity-type: entity-type,
        certification-type: certification-type,
        issued-date: stacks-block-height,
        expiry-date: expiry-date,
        certifying-body: tx-sender,
        status: status-verified
      }
    )
    
    (var-set next-certification-id (+ certification-id u1))
    (ok certification-id)
  )
)

;; ===== PRICING FUNCTIONS =====

(define-public (set-final-price (product-id uint) (price uint))
  (let
    (
      (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
    )
    (asserts! (is-eq (get artisan product-data) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status product-data) status-completed) err-invalid-status)
    
    (map-set products
      { product-id: product-id }
      (merge product-data { final-price: (some price) })
    )
    (ok true)
  )
)

;; ===== READ-ONLY FUNCTIONS =====

(define-read-only (get-material (material-id uint))
  (map-get? materials { material-id: material-id })
)

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-quality-check (product-id uint))
  (map-get? quality-checks { product-id: product-id })
)

(define-read-only (get-certification (certification-id uint))
  (map-get? certifications { certification-id: certification-id })
)

(define-read-only (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers { verifier: verifier })
    verifier-data (get authorized verifier-data)
    false
  )
)

(define-read-only (get-product-traceability (product-id uint))
  (let
    (
      (product-data (map-get? products { product-id: product-id }))
      (quality-data (map-get? quality-checks { product-id: product-id }))
    )
    {
      product: product-data,
      quality-check: quality-data
    }
  )
)

;; ===== PRIVATE HELPER FUNCTIONS =====

(define-private (check-material-verified (material-id uint) (acc bool))
  (let
    (
      (material-data (map-get? materials { material-id: material-id }))
    )
    (and acc
      (match material-data
        data (is-eq (get verification-status data) status-verified)
        false
      )
    )
  )
)
