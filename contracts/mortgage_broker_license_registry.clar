;; title: mortgage_broker_license_registry
;; version: 1.0.0
;; summary: Smart contract for Mortgage Broker License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-licenses uint u0)
(define-data-var registry-active bool true)

(define-map brokers
  { broker-id: principal }
  { 
    name: (string-ascii 100),
    license-number: (string-ascii 20),
    status: (string-ascii 10),
    created-at: uint,
    expires-at: uint,
    compliance-score: uint
  }
)

(define-map license-lookup
  { license-number: (string-ascii 20) }
  { broker-id: principal }
)

(define-map compliance-records
  { broker-id: principal }
  { 
    last-audit: uint,
    violations: uint,
    verified: bool
  }
)

(define-read-only (get-broker-info (broker-id principal))
  (map-get? brokers { broker-id: broker-id })
)

(define-read-only (get-license-holder (license-number (string-ascii 20)))
  (map-get? license-lookup { license-number: license-number })
)

(define-read-only (is-license-valid (broker-id principal))
  (match (map-get? brokers { broker-id: broker-id })
    broker-data 
      (and 
        (is-eq (get status broker-data) "active")
        (>= (get expires-at broker-data) burn-block-height)
      )
    false
  )
)

(define-public (register-broker 
  (broker-id principal)
  (name (string-ascii 100))
  (license-number (string-ascii 20))
  (validity-period uint)
)
  (begin
    (asserts! (var-get registry-active) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? brokers { broker-id: broker-id })) (err ERR-ALREADY-EXISTS))
    (asserts! (> validity-period u0) (err ERR-INVALID-LICENSE))
    
    (map-set brokers
      { broker-id: broker-id }
      {
        name: name,
        license-number: license-number,
        status: "active",
        created-at: burn-block-height,
        expires-at: (+ burn-block-height validity-period),
        compliance-score: u100
      }
    )
    
    (map-set license-lookup
      { license-number: license-number }
      { broker-id: broker-id }
    )
    
    (map-set compliance-records
      { broker-id: broker-id }
      {
        last-audit: burn-block-height,
        violations: u0,
        verified: true
      }
    )
    
    (var-set total-licenses (+ (var-get total-licenses) u1))
    (ok true)
  )
)

(define-public (update-compliance-score 
  (broker-id principal)
  (new-score uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (<= new-score u100) (err ERR-INVALID-LICENSE))
    
    (match (map-get? brokers { broker-id: broker-id })
      broker-data
        (begin
          (map-set brokers
            { broker-id: broker-id }
            (merge broker-data { compliance-score: new-score })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-license (broker-id principal) (additional-period uint))
  (begin
    (asserts! (> additional-period u0) (err ERR-INVALID-LICENSE))
    
    (match (map-get? brokers { broker-id: broker-id })
      broker-data
        (begin
          (map-set brokers
            { broker-id: broker-id }
            (merge broker-data { expires-at: (+ (get expires-at broker-data) additional-period) })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (suspend-license (broker-id principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    
    (match (map-get? brokers { broker-id: broker-id })
      broker-data
        (begin
          (map-set brokers
            { broker-id: broker-id }
            (merge broker-data { status: "suspended" })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
