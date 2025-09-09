;; Seasonal Retail Inventory Management
;; Contract: seasonal-inventory
;; Summary: Core seasonal retail functionality for demand forecasting, inventory planning,
;; supplier coordination, and markdown optimization.

;; ========== Constants & Errors ==========
(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_NOT_FOUND u101)
(define-constant ERR_EXISTS u102)
(define-constant ERR_INVALID u103)

;; ========== Admin & Roles ==========
(define-data-var admin principal tx-sender)
(define-map operators { who: principal } { enabled: bool })

(define-read-only (get-admin) (ok (var-get admin)))

(define-public (set-admin (new principal))
  (begin
    (try! (assert-admin))
    (ok (var-set admin new))))

(define-public (set-operator (who principal) (enabled bool))
  (begin
    (try! (assert-admin))
    (map-set operators { who: who } { enabled: enabled })
    (ok true)))

(define-read-only (is-operator (who principal))
  (default-to false (get enabled (map-get? operators { who: who }))))

(define-private (assert-admin)
  (if (is-eq tx-sender (var-get admin)) (ok true) (err ERR_UNAUTHORIZED)))

(define-private (assert-operator-or-admin)
  (if (or (is-eq tx-sender (var-get admin)) (is-operator tx-sender)) (ok true) (err ERR_UNAUTHORIZED)))

;; Helper functions for maximum and minimum of two values
(define-private (max (a uint) (b uint))
  (if (>= a b) a b))

(define-private (min (a uint) (b uint))
  (if (<= a b) a b))

;; ========== Data Structures ==========

;; Products indexed by SKU
(define-map products
  { sku: uint }
  {
    name: (string-utf8 64),
    season-id: uint,
    price-cents: uint,
    safety-stock: uint,
    reorder-point: uint,
    lead-time-days: uint,
    current-stock: uint,
    active: bool
  })

;; Demand forecasts per (sku, period-id)
(define-map forecasts
  { sku: uint, period-id: uint }
  {
    qty: uint,
    method: (string-utf8 32),
    updated-by: principal,
    updated-at: uint
  })

;; Suppliers master
(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-utf8 64),
    lead-time-days: uint,
    min-order-qty: uint,
    active: bool
  })

;; Product-supplier links with simple priority and last cost
(define-map product-suppliers
  { sku: uint, supplier-id: uint }
  {
    priority: uint,
    last-cost-cents: uint
  })

;; Purchase plans per (sku, period-id)
(define-map purchase-plans
  { sku: uint, period-id: uint }
  {
    planned-order: uint,
    supplier-id: uint,
    eta-period: uint,
    planned-by: principal,
    planned-at: uint
  })

;; Markdown decisions per (sku, period-id)
(define-map markdowns
  { sku: uint, period-id: uint }
  {
    new-price-cents: uint,
    reason: (string-utf8 64),
    approved: bool,
    decided-by: principal,
    decided-at: uint
  })

;; ========== Product Management ==========

(define-public (add-product
  (sku uint)
  (name (string-utf8 64))
  (season-id uint)
  (price-cents uint)
  (safety-stock uint)
  (reorder-point uint)
  (lead-time-days uint))
  (begin
    (try! (assert-admin))
    (if (is-some (map-get? products { sku: sku })) (err ERR_EXISTS)
      (begin
        (map-set products { sku: sku }
          {
            name: name,
            season-id: season-id,
            price-cents: price-cents,
            safety-stock: safety-stock,
            reorder-point: reorder-point,
            lead-time-days: lead-time-days,
            current-stock: u0,
            active: true
          })
        (ok true)))))

(define-public (set-product-active (sku uint) (active bool))
  (begin
    (try! (assert-admin))
    (match (map-get? products { sku: sku }) prod
      (begin
        (map-set products { sku: sku } (merge prod { active: active }))
        (ok true))
      (err ERR_NOT_FOUND))))

(define-public (set-stock (sku uint) (qty uint))
  (begin
    (try! (assert-operator-or-admin))
    (match (map-get? products { sku: sku }) prod
      (begin
        (map-set products { sku: sku } (merge prod { current-stock: qty }))
        (ok true))
      (err ERR_NOT_FOUND))))

(define-read-only (get-product (sku uint))
  (ok (map-get? products { sku: sku })))

;; ========== Forecasting ==========

(define-public (set-forecast
  (sku uint)
  (period-id uint)
  (qty uint)
  (method (string-utf8 32))
  (timestamp uint))
  (begin
    (try! (assert-operator-or-admin))
    (if (is-some (map-get? products { sku: sku }))
      (begin
        (map-set forecasts { sku: sku, period-id: period-id }
          { qty: qty, method: method, updated-by: tx-sender, updated-at: timestamp })
        (ok true))
      (err ERR_NOT_FOUND))))

(define-read-only (get-forecast (sku uint) (period-id uint))
  (ok (map-get? forecasts { sku: sku, period-id: period-id })))

;; ========== Suppliers ==========

(define-public (upsert-supplier
  (supplier-id uint)
  (name (string-utf8 64))
  (lead-time-days uint)
  (min-order-qty uint)
  (active bool))
  (begin
    (try! (assert-admin))
    (map-set suppliers { supplier-id: supplier-id }
      { name: name, lead-time-days: lead-time-days, min-order-qty: min-order-qty, active: active })
    (ok true)))

(define-public (link-supplier
  (sku uint)
  (supplier-id uint)
  (priority uint)
  (last-cost-cents uint))
  (begin
    (try! (assert-admin))
    (if (and (is-some (map-get? products { sku: sku })) (is-some (map-get? suppliers { supplier-id: supplier-id })))
      (begin
        (map-set product-suppliers { sku: sku, supplier-id: supplier-id }
          { priority: priority, last-cost-cents: last-cost-cents })
        (ok true))
      (err ERR_NOT_FOUND))))

(define-read-only (get-supplier (supplier-id uint))
  (ok (map-get? suppliers { supplier-id: supplier-id })))

(define-read-only (get-product-supplier (sku uint) (supplier-id uint))
  (ok (map-get? product-suppliers { sku: sku, supplier-id: supplier-id })))

;; ========== Inventory Planning ==========

(define-private (choose-supplier (sku uint))
  (let
    (
      ;; simplistic choice: find the linked supplier with lowest priority value (1 is highest)
      ;; Since Clarity lacks iteration over maps, require caller to specify supplier explicitly
      ;; or fall back to supplier-id u1 if linked. We'll use u1 by convention if present.
      (maybe (map-get? product-suppliers { sku: sku, supplier-id: u1 }))
    )
    (match maybe ps (ok u1) (err ERR_NOT_FOUND))))

(define-public (plan-inventory
  (sku uint)
  (period-id uint)
  (forecast-qty uint)
  (eta-period uint)
  (timestamp uint))
  (begin
    (try! (assert-operator-or-admin))
    (match (map-get? products { sku: sku }) prod
      (let
        (
          (current (get current-stock prod))
          (safety (get safety-stock prod))
          (reorder (get reorder-point prod))
          (needed (if (>= (+ forecast-qty safety) current)
                    (- (+ forecast-qty safety) current)
                    u0))
          (needed-rp (if (> reorder u0) (max needed reorder) needed))
          (supplier-id (unwrap! (choose-supplier sku) (err ERR_NOT_FOUND)))
        )
        (begin
          (map-set purchase-plans { sku: sku, period-id: period-id }
            { planned-order: needed-rp,
              supplier-id: supplier-id,
              eta-period: eta-period,
              planned-by: tx-sender,
              planned-at: timestamp })
          (ok needed-rp)))
      (err ERR_NOT_FOUND))))

(define-read-only (get-purchase-plan (sku uint) (period-id uint))
  (ok (map-get? purchase-plans { sku: sku, period-id: period-id })))

;; ========== Markdown Optimization ==========

(define-read-only (suggest-markdown
  (current-price-cents uint)
  (remaining-qty uint)
  (forecast-qty uint)
  (days-left uint))
  (let
    (
      (excess (if (> remaining-qty forecast-qty) (- remaining-qty forecast-qty) u0))
      (ratio (if (> forecast-qty u0) (/ (* u100 excess) forecast-qty) u0))
      ;; heuristic: discount tiers by excess ratio and time pressure
      (time-factor (if (> days-left u0) (/ u100 days-left) u100))
      (base-disc (if (>= ratio u100) u30 (if (>= ratio u50) u20 (if (>= ratio u25) u10 u0))))
      (disc (min u50 (+ base-disc (min u20 (/ time-factor u5)))))
      (new-price (max u1 (/ (* current-price-cents (- u100 disc)) u100)))
    )
    (ok { discount-pct: disc, new-price-cents: new-price })))

(define-public (set-markdown
  (sku uint)
  (period-id uint)
  (new-price-cents uint)
  (reason (string-utf8 64))
  (timestamp uint))
  (begin
    (try! (assert-admin))
    (match (map-get? products { sku: sku }) prod
      (if (and (get active prod) (> (get price-cents prod) new-price-cents))
        (begin
          (map-set markdowns { sku: sku, period-id: period-id }
            { new-price-cents: new-price-cents, reason: reason, approved: true, decided-by: tx-sender, decided-at: timestamp })
          (map-set products { sku: sku } (merge prod { price-cents: new-price-cents }))
          (ok true))
        (err ERR_INVALID))
      (err ERR_NOT_FOUND))))

(define-read-only (get-markdown (sku uint) (period-id uint))
  (ok (map-get? markdowns { sku: sku, period-id: period-id })))
