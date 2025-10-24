(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-capacity (err u104))

(define-data-var fuel-sale-nonce uint u0)
(define-data-var parking-spot-nonce uint u0)
(define-data-var service-request-nonce uint u0)

(define-map fuel-sales
  { sale-id: uint }
  {
    driver: principal,
    fuel-type: (string-ascii 20),
    gallons: uint,
    price-per-gallon: uint,
    total-amount: uint,
    sale-date: uint,
    payment-method: (string-ascii 20)
  }
)

(define-map parking-spots
  { spot-id: uint }
  {
    spot-number: (string-ascii 20),
    occupied: bool,
    driver: (optional principal),
    check-in: (optional uint),
    check-out: (optional uint),
    rate-per-hour: uint
  }
)

(define-map driver-amenities
  { driver: principal, amenity-id: uint }
  {
    amenity-type: (string-ascii 50),
    usage-date: uint,
    cost: uint,
    notes: (string-ascii 200)
  }
)

(define-map maintenance-requests
  { request-id: uint }
  {
    driver: principal,
    vehicle-info: (string-ascii 100),
    service-type: (string-ascii 50),
    request-date: uint,
    status: (string-ascii 20),
    completion-date: (optional uint),
    cost: uint
  }
)

(define-map facility-stats
  { period: uint }
  {
    total-fuel-sales: uint,
    total-parking-revenue: uint,
    total-amenity-revenue: uint,
    total-maintenance-revenue: uint,
    vehicles-serviced: uint
  }
)

(define-public (record-fuel-sale (fuel-type (string-ascii 20)) (gallons uint) (price-per-gallon uint) (payment-method (string-ascii 20)))
  (let
    (
      (sale-id (+ (var-get fuel-sale-nonce) u1))
      (total (* gallons price-per-gallon))
    )
    (map-set fuel-sales
      { sale-id: sale-id }
      {
        driver: tx-sender,
        fuel-type: fuel-type,
        gallons: gallons,
        price-per-gallon: price-per-gallon,
        total-amount: total,
        sale-date: stacks-block-height,
        payment-method: payment-method
      }
    )
    (var-set fuel-sale-nonce sale-id)
    (ok sale-id)
  )
)

(define-public (create-parking-spot (spot-number (string-ascii 20)) (rate uint))
  (let
    (
      (spot-id (+ (var-get parking-spot-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set parking-spots
      { spot-id: spot-id }
      {
        spot-number: spot-number,
        occupied: false,
        driver: none,
        check-in: none,
        check-out: none,
        rate-per-hour: rate
      }
    )
    (var-set parking-spot-nonce spot-id)
    (ok spot-id)
  )
)

(define-public (check-in-parking (spot-id uint))
  (let
    (
      (spot (unwrap! (map-get? parking-spots { spot-id: spot-id }) err-not-found))
    )
    (asserts! (not (get occupied spot)) err-insufficient-capacity)
    (map-set parking-spots
      { spot-id: spot-id }
      (merge spot { occupied: true, driver: (some tx-sender), check-in: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-public (check-out-parking (spot-id uint))
  (let
    (
      (spot (unwrap! (map-get? parking-spots { spot-id: spot-id }) err-not-found))
    )
    (asserts! (is-eq (some tx-sender) (get driver spot)) err-unauthorized)
    (map-set parking-spots
      { spot-id: spot-id }
      (merge spot { occupied: false, driver: none, check-out: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-public (use-amenity (amenity-id uint) (amenity-type (string-ascii 50)) (cost uint) (notes (string-ascii 200)))
  (begin
    (map-set driver-amenities
      { driver: tx-sender, amenity-id: amenity-id }
      {
        amenity-type: amenity-type,
        usage-date: stacks-block-height,
        cost: cost,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (request-maintenance (vehicle-info (string-ascii 100)) (service-type (string-ascii 50)) (cost uint))
  (let
    (
      (request-id (+ (var-get service-request-nonce) u1))
    )
    (map-set maintenance-requests
      { request-id: request-id }
      {
        driver: tx-sender,
        vehicle-info: vehicle-info,
        service-type: service-type,
        request-date: stacks-block-height,
        status: "pending",
        completion-date: none,
        cost: cost
      }
    )
    (var-set service-request-nonce request-id)
    (ok request-id)
  )
)

(define-public (complete-maintenance (request-id uint))
  (let
    (
      (request (unwrap! (map-get? maintenance-requests { request-id: request-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set maintenance-requests
      { request-id: request-id }
      (merge request { status: "completed", completion-date: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-public (update-facility-stats (period uint) (fuel-sales-total uint) (parking-revenue uint) (amenity-revenue uint) (maintenance-revenue uint) (vehicles uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set facility-stats
      { period: period }
      {
        total-fuel-sales: fuel-sales-total,
        total-parking-revenue: parking-revenue,
        total-amenity-revenue: amenity-revenue,
        total-maintenance-revenue: maintenance-revenue,
        vehicles-serviced: vehicles
      }
    )
    (ok true)
  )
)

(define-read-only (get-fuel-sale (sale-id uint))
  (ok (map-get? fuel-sales { sale-id: sale-id }))
)

(define-read-only (get-parking-spot (spot-id uint))
  (ok (map-get? parking-spots { spot-id: spot-id }))
)

(define-read-only (get-amenity-usage (driver principal) (amenity-id uint))
  (ok (map-get? driver-amenities { driver: driver, amenity-id: amenity-id }))
)

(define-read-only (get-maintenance-request (request-id uint))
  (ok (map-get? maintenance-requests { request-id: request-id }))
)

(define-read-only (get-facility-stats (period uint))
  (ok (map-get? facility-stats { period: period }))
)

(define-read-only (get-fuel-sale-count)
  (ok (var-get fuel-sale-nonce))
)
