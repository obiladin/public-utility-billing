;; utility-biller.clar
;; Public Utility Billing System - Manages water, sewer, and electric services with automated meter reading and billing

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ACCOUNT_NOT_FOUND (err u101))
(define-constant ERR_ACCOUNT_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INVALID_READING (err u104))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u105))
(define-constant ERR_BILL_NOT_FOUND (err u106))

;; Utility Types
(define-constant UTILITY_WATER u1)
(define-constant UTILITY_ELECTRIC u2)
(define-constant UTILITY_SEWER u3)
(define-constant UTILITY_GAS u4)

;; Data Variables
(define-data-var account-counter uint u0)
(define-data-var bill-counter uint u0)
(define-data-var payment-counter uint u0)

;; Rate structures (per unit)
(define-data-var water-rate uint u15)  ;; per 100 gallons
(define-data-var electric-rate uint u12) ;; per kWh
(define-data-var sewer-rate uint u10)  ;; per 100 gallons
(define-data-var gas-rate uint u8)     ;; per therm

;; Data Maps
(define-map utility-accounts
  { account-id: uint }
  {
    customer: principal,
    service-address: (string-ascii 200),
    account-number: (string-ascii 50),
    utility-types: (list 4 uint),
    is-active: bool,
    creation-date: uint,
    last-payment-date: uint,
    total-balance: uint
  }
)

(define-map meter-readings
  { account-id: uint, reading-id: uint }
  {
    utility-type: uint,
    previous-reading: uint,
    current-reading: uint,
    reading-date: uint,
    consumption: uint,
    reader: principal
  }
)

(define-map billing-records
  { bill-id: uint }
  {
    account-id: uint,
    billing-period-start: uint,
    billing-period-end: uint,
    water-charge: uint,
    electric-charge: uint,
    sewer-charge: uint,
    gas-charge: uint,
    total-amount: uint,
    amount-paid: uint,
    is-paid: bool,
    due-date: uint
  }
)

(define-map payment-history
  { payment-id: uint }
  {
    account-id: uint,
    bill-id: uint,
    payment-amount: uint,
    payment-date: uint,
    payment-method: (string-ascii 50),
    payer: principal
  }
)

(define-map customer-accounts
  { customer: principal, account-id: uint }
  { is-linked: bool }
)

(define-map authorized-readers
  { reader: principal }
  { is-authorized: bool, reader-name: (string-ascii 100) }
)

;; Private Functions
(define-private (is-authorized-reader (reader principal))
  (default-to false
    (get is-authorized (map-get? authorized-readers { reader: reader }))
  )
)

(define-private (calculate-water-charge (consumption uint))
  (/ (* consumption (var-get water-rate)) u100)
)

(define-private (calculate-electric-charge (consumption uint))
  (* consumption (var-get electric-rate))
)

(define-private (calculate-sewer-charge (consumption uint))
  (/ (* consumption (var-get sewer-rate)) u100)
)

(define-private (calculate-gas-charge (consumption uint))
  (* consumption (var-get gas-rate))
)

;; Public Functions

;; Add authorized meter reader (admin only)
(define-public (add-authorized-reader (reader principal) (reader-name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-readers
      { reader: reader }
      { is-authorized: true, reader-name: reader-name }
    ))
  )
)

;; Update utility rates (admin only)
(define-public (update-rates 
    (new-water-rate uint) 
    (new-electric-rate uint) 
    (new-sewer-rate uint)
    (new-gas-rate uint)
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set water-rate new-water-rate)
    (var-set electric-rate new-electric-rate)
    (var-set sewer-rate new-sewer-rate)
    (var-set gas-rate new-gas-rate)
    (ok true)
  )
)

;; Create new utility account
(define-public (create-account
    (customer principal)
    (service-address (string-ascii 200))
    (account-number (string-ascii 50))
    (utility-types (list 4 uint))
  )
  (let
    (
      (new-account-id (+ (var-get account-counter) u1))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-reader tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set utility-accounts
      { account-id: new-account-id }
      {
        customer: customer,
        service-address: service-address,
        account-number: account-number,
        utility-types: utility-types,
        is-active: true,
        creation-date: stacks-block-height,
        last-payment-date: u0,
        total-balance: u0
      }
    )
    
    (map-set customer-accounts
      { customer: customer, account-id: new-account-id }
      { is-linked: true }
    )
    
    (var-set account-counter new-account-id)
    (ok new-account-id)
  )
)

;; Record meter reading
(define-public (record-meter-reading
    (account-id uint)
    (reading-id uint)
    (utility-type uint)
    (current-reading uint)
    (previous-reading uint)
  )
  (let
    (
      (account (unwrap! (map-get? utility-accounts { account-id: account-id }) ERR_ACCOUNT_NOT_FOUND))
      (consumption (- current-reading previous-reading))
    )
    (asserts! (is-authorized-reader tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active account) ERR_UNAUTHORIZED)
    (asserts! (>= current-reading previous-reading) ERR_INVALID_READING)
    
    (ok (map-set meter-readings
      { account-id: account-id, reading-id: reading-id }
      {
        utility-type: utility-type,
        previous-reading: previous-reading,
        current-reading: current-reading,
        reading-date: stacks-block-height,
        consumption: consumption,
        reader: tx-sender
      }
    ))
  )
)

;; Generate bill
(define-public (generate-bill
    (account-id uint)
    (period-start uint)
    (period-end uint)
    (water-consumption uint)
    (electric-consumption uint)
    (sewer-consumption uint)
    (gas-consumption uint)
    (due-date uint)
  )
  (let
    (
      (new-bill-id (+ (var-get bill-counter) u1))
      (account (unwrap! (map-get? utility-accounts { account-id: account-id }) ERR_ACCOUNT_NOT_FOUND))
      (water-charge (calculate-water-charge water-consumption))
      (electric-charge (calculate-electric-charge electric-consumption))
      (sewer-charge (calculate-sewer-charge sewer-consumption))
      (gas-charge (calculate-gas-charge gas-consumption))
      (total (+ (+ water-charge electric-charge) (+ sewer-charge gas-charge)))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-reader tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set billing-records
      { bill-id: new-bill-id }
      {
        account-id: account-id,
        billing-period-start: period-start,
        billing-period-end: period-end,
        water-charge: water-charge,
        electric-charge: electric-charge,
        sewer-charge: sewer-charge,
        gas-charge: gas-charge,
        total-amount: total,
        amount-paid: u0,
        is-paid: false,
        due-date: due-date
      }
    )
    
    ;; Update account balance
    (map-set utility-accounts
      { account-id: account-id }
      (merge account { total-balance: (+ (get total-balance account) total) })
    )
    
    (var-set bill-counter new-bill-id)
    (ok new-bill-id)
  )
)

;; Process payment
(define-public (process-payment
    (bill-id uint)
    (payment-amount uint)
    (payment-method (string-ascii 50))
  )
  (let
    (
      (bill (unwrap! (map-get? billing-records { bill-id: bill-id }) ERR_BILL_NOT_FOUND))
      (account-id (get account-id bill))
      (account (unwrap! (map-get? utility-accounts { account-id: account-id }) ERR_ACCOUNT_NOT_FOUND))
      (new-payment-id (+ (var-get payment-counter) u1))
      (remaining-amount (- (get total-amount bill) (get amount-paid bill)))
    )
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= payment-amount remaining-amount) ERR_INVALID_AMOUNT)
    
    ;; Record payment
    (map-set payment-history
      { payment-id: new-payment-id }
      {
        account-id: account-id,
        bill-id: bill-id,
        payment-amount: payment-amount,
        payment-date: stacks-block-height,
        payment-method: payment-method,
        payer: tx-sender
      }
    )
    
    ;; Update bill
    (let
      (
        (new-amount-paid (+ (get amount-paid bill) payment-amount))
        (is-fully-paid (is-eq new-amount-paid (get total-amount bill)))
      )
      (map-set billing-records
        { bill-id: bill-id }
        (merge bill {
          amount-paid: new-amount-paid,
          is-paid: is-fully-paid
        })
      )
      
      ;; Update account
      (map-set utility-accounts
        { account-id: account-id }
        (merge account {
          total-balance: (- (get total-balance account) payment-amount),
          last-payment-date: stacks-block-height
        })
      )
    )
    
    (var-set payment-counter new-payment-id)
    (ok new-payment-id)
  )
)

;; Deactivate account
(define-public (deactivate-account (account-id uint))
  (let
    (
      (account (unwrap! (map-get? utility-accounts { account-id: account-id }) ERR_ACCOUNT_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get customer account))) ERR_UNAUTHORIZED)
    
    (ok (map-set utility-accounts
      { account-id: account-id }
      (merge account { is-active: false })
    ))
  )
)

;; Read-Only Functions

;; Get account details
(define-read-only (get-account (account-id uint))
  (map-get? utility-accounts { account-id: account-id })
)

;; Get meter reading
(define-read-only (get-meter-reading (account-id uint) (reading-id uint))
  (map-get? meter-readings { account-id: account-id, reading-id: reading-id })
)

;; Get bill details
(define-read-only (get-bill (bill-id uint))
  (map-get? billing-records { bill-id: bill-id })
)

;; Get payment details
(define-read-only (get-payment (payment-id uint))
  (map-get? payment-history { payment-id: payment-id })
)

;; Check if customer has account
(define-read-only (check-customer-account (customer principal) (account-id uint))
  (default-to false
    (get is-linked (map-get? customer-accounts { customer: customer, account-id: account-id }))
  )
)

;; Get current rates
(define-read-only (get-current-rates)
  (ok {
    water-rate: (var-get water-rate),
    electric-rate: (var-get electric-rate),
    sewer-rate: (var-get sewer-rate),
    gas-rate: (var-get gas-rate)
  })
)

;; Get account count
(define-read-only (get-account-count)
  (ok (var-get account-counter))
)

;; Get bill count
(define-read-only (get-bill-count)
  (ok (var-get bill-counter))
)

