;; Financing Platform for Commercial Solar PPA
;; Manages customer acquisition, contract negotiation, installation coordination, and performance monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

;; Data Variables
(define-data-var customer-counter uint u0)
(define-data-var installation-counter uint u0)

;; Data Maps
(define-map customers
  { customer-id: uint }
  {
    business-name: (string-ascii 100),
    contact: principal,
    acquisition-date: uint,
    estimated-capacity: uint,
    status: (string-ascii 20)
  }
)

(define-map ppa-contracts
  { customer-id: uint }
  {
    rate-per-kwh: uint,
    term-years: uint,
    contract-date: uint,
    system-size: uint,
    signed: bool,
    signatory: (optional principal)
  }
)

(define-map installations
  { installation-id: uint }
  {
    customer-id: uint,
    scheduled-date: uint,
    completion-date: (optional uint),
    installer: principal,
    status: (string-ascii 20),
    system-capacity: uint
  }
)

(define-map performance-data
  { installation-id: uint, period: uint }
  {
    energy-generated: uint,
    uptime-percentage: uint,
    recorded-date: uint,
    monitoring-system: (string-ascii 50)
  }
)

;; Public Functions

(define-public (register-customer (business-name (string-ascii 100)) (estimated-capacity uint))
  (let
    (
      (customer-id (+ (var-get customer-counter) u1))
    )
    (map-set customers
      { customer-id: customer-id }
      {
        business-name: business-name,
        contact: tx-sender,
        acquisition-date: stacks-block-height,
        estimated-capacity: estimated-capacity,
        status: "prospecting"
      }
    )
    (var-set customer-counter customer-id)
    (ok customer-id)
  )
)

(define-public (create-ppa-contract (customer-id uint) (rate-per-kwh uint) (term-years uint) (system-size uint))
  (let
    (
      (customer (map-get? customers { customer-id: customer-id }))
    )
    (asserts! (is-some customer) err-not-found)
    (map-set ppa-contracts
      { customer-id: customer-id }
      {
        rate-per-kwh: rate-per-kwh,
        term-years: term-years,
        contract-date: stacks-block-height,
        system-size: system-size,
        signed: false,
        signatory: none
      }
    )
    (map-set customers
      { customer-id: customer-id }
      (merge (unwrap-panic customer) { status: "negotiating" })
    )
    (ok true)
  )
)

(define-public (sign-ppa-contract (customer-id uint))
  (let
    (
      (customer (map-get? customers { customer-id: customer-id }))
      (contract (map-get? ppa-contracts { customer-id: customer-id }))
    )
    (asserts! (is-some customer) err-not-found)
    (asserts! (is-some contract) err-not-found)
    (asserts! (is-eq (get contact (unwrap-panic customer)) tx-sender) err-unauthorized)
    (map-set ppa-contracts
      { customer-id: customer-id }
      (merge (unwrap-panic contract) 
        { 
          signed: true,
          signatory: (some tx-sender)
        }
      )
    )
    (map-set customers
      { customer-id: customer-id }
      (merge (unwrap-panic customer) { status: "contracted" })
    )
    (ok true)
  )
)

(define-public (schedule-installation (customer-id uint) (scheduled-date uint) (system-capacity uint))
  (let
    (
      (installation-id (+ (var-get installation-counter) u1))
      (customer (map-get? customers { customer-id: customer-id }))
    )
    (asserts! (is-some customer) err-not-found)
    (map-set installations
      { installation-id: installation-id }
      {
        customer-id: customer-id,
        scheduled-date: scheduled-date,
        completion-date: none,
        installer: tx-sender,
        status: "scheduled",
        system-capacity: system-capacity
      }
    )
    (var-set installation-counter installation-id)
    (ok installation-id)
  )
)

(define-public (complete-installation (installation-id uint))
  (let
    (
      (installation (map-get? installations { installation-id: installation-id }))
    )
    (asserts! (is-some installation) err-not-found)
    (asserts! (is-eq (get installer (unwrap-panic installation)) tx-sender) err-unauthorized)
    (map-set installations
      { installation-id: installation-id }
      (merge (unwrap-panic installation) 
        { 
          completion-date: (some stacks-block-height),
          status: "operational"
        }
      )
    )
    (ok true)
  )
)

(define-public (record-performance (installation-id uint) (period uint) (energy-generated uint) (uptime-percentage uint) (monitoring-system (string-ascii 50)))
  (let
    (
      (installation (map-get? installations { installation-id: installation-id }))
    )
    (asserts! (is-some installation) err-not-found)
    (map-set performance-data
      { installation-id: installation-id, period: period }
      {
        energy-generated: energy-generated,
        uptime-percentage: uptime-percentage,
        recorded-date: stacks-block-height,
        monitoring-system: monitoring-system
      }
    )
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-customer (customer-id uint))
  (ok (map-get? customers { customer-id: customer-id }))
)

(define-read-only (get-ppa-contract (customer-id uint))
  (ok (map-get? ppa-contracts { customer-id: customer-id }))
)

(define-read-only (get-installation (installation-id uint))
  (ok (map-get? installations { installation-id: installation-id }))
)

(define-read-only (get-performance (installation-id uint) (period uint))
  (ok (map-get? performance-data { installation-id: installation-id, period: period }))
)

(define-read-only (get-customer-count)
  (ok (var-get customer-counter))
)

(define-read-only (get-installation-count)
  (ok (var-get installation-counter))
)
