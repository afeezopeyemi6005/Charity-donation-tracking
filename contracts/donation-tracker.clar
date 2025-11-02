;; Charity Donation Tracking System
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-data-var donation-counter uint u0)
(define-data-var campaign-counter uint u0)
(define-map donations
  { donation-id: uint }
  { donor: principal, campaign-id: uint, amount: uint, donated-at: uint, allocated: bool, impact-score: uint }
)
(define-map campaigns
  { campaign-id: uint }
  { charity: principal, name: (string-ascii 100), goal: uint, raised: uint, spent: uint, status: (string-ascii 20), beneficiaries: uint }
)
(define-map charities
  { charity: principal }
  { registered: bool, name: (string-ascii 100), total-raised: uint, total-spent: uint, transparency-score: uint, donor-count: uint }
)
(define-map fund-allocations
  { campaign-id: uint, allocation-id: uint }
  { amount: uint, purpose: (string-utf8 256), allocated-at: uint, completed: bool, proof-hash: (buff 32) }
)
(define-map impact-reports
  { campaign-id: uint }
  { beneficiaries-helped: uint, impact-description: (string-utf8 512), metrics: (string-utf8 256), reported-at: uint, verified: bool }
)
(define-map donor-history
  { donor: principal }
  { total-donated: uint, campaigns-supported: uint, tax-deductible: uint, first-donation: uint }
)
(define-read-only (get-donation (donation-id uint))
  (ok (map-get? donations { donation-id: donation-id }))
)
(define-read-only (get-campaign (campaign-id uint))
  (ok (map-get? campaigns { campaign-id: campaign-id }))
)
(define-read-only (get-charity (charity principal))
  (ok (map-get? charities { charity: charity }))
)
(define-read-only (get-donor-history (donor principal))
  (ok (map-get? donor-history { donor: donor }))
)
(define-read-only (get-impact-report (campaign-id uint))
  (ok (map-get? impact-reports { campaign-id: campaign-id }))
)
(define-public (register-charity (name (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? charities { charity: tx-sender })) err-unauthorized)
    (map-set charities { charity: tx-sender }
      { registered: true, name: name, total-raised: u0, total-spent: u0, transparency-score: u100, donor-count: u0 }
    )
    (ok true)
  )
)
(define-public (create-campaign (name (string-ascii 100)) (goal uint))
  (let
    ((campaign-id (+ (var-get campaign-counter) u1))
     (charity-info (unwrap! (map-get? charities { charity: tx-sender }) err-unauthorized)))
    (asserts! (get registered charity-info) err-unauthorized)
    (asserts! (> goal u0) err-invalid-amount)
    (map-set campaigns { campaign-id: campaign-id }
      { charity: tx-sender, name: name, goal: goal, raised: u0, spent: u0, status: "active", beneficiaries: u0 }
    )
    (var-set campaign-counter campaign-id)
    (ok campaign-id)
  )
)
(define-public (donate (campaign-id uint) (amount uint))
  (let
    ((donation-id (+ (var-get donation-counter) u1))
     (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
     (charity-info (unwrap! (map-get? charities { charity: (get charity campaign) }) err-not-found))
     (donor-info (default-to { total-donated: u0, campaigns-supported: u0, tax-deductible: u0, first-donation: block-height }
                   (map-get? donor-history { donor: tx-sender }))))
    (asserts! (is-eq (get status campaign) "active") err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (map-set donations { donation-id: donation-id }
      { donor: tx-sender, campaign-id: campaign-id, amount: amount, donated-at: block-height, allocated: false, impact-score: u0 }
    )
    (map-set campaigns { campaign-id: campaign-id }
      (merge campaign { raised: (+ (get raised campaign) amount) })
    )
    (map-set charities { charity: (get charity campaign) }
      (merge charity-info { 
        total-raised: (+ (get total-raised charity-info) amount),
        donor-count: (+ (get donor-count charity-info) u1)
      })
    )
    (map-set donor-history { donor: tx-sender }
      (merge donor-info {
        total-donated: (+ (get total-donated donor-info) amount),
        campaigns-supported: (+ (get campaigns-supported donor-info) u1),
        tax-deductible: (+ (get tax-deductible donor-info) amount)
      })
    )
    (var-set donation-counter donation-id)
    (ok donation-id)
  )
)
(define-public (allocate-funds
  (campaign-id uint)
  (allocation-id uint)
  (amount uint)
  (purpose (string-utf8 256))
  (proof-hash (buff 32))
)
  (let
    ((campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
     (charity-info (unwrap! (map-get? charities { charity: tx-sender }) err-not-found)))
    (asserts! (is-eq (get charity campaign) tx-sender) err-unauthorized)
    (asserts! (<= (+ (get spent campaign) amount) (get raised campaign)) err-invalid-amount)
    (map-set fund-allocations { campaign-id: campaign-id, allocation-id: allocation-id }
      { amount: amount, purpose: purpose, allocated-at: block-height, completed: false, proof-hash: proof-hash }
    )
    (map-set campaigns { campaign-id: campaign-id }
      (merge campaign { spent: (+ (get spent campaign) amount) })
    )
    (map-set charities { charity: tx-sender }
      (merge charity-info { total-spent: (+ (get total-spent charity-info) amount) })
    )
    (ok true)
  )
)
(define-public (submit-impact-report
  (campaign-id uint)
  (beneficiaries-helped uint)
  (impact-description (string-utf8 512))
  (metrics (string-utf8 256))
)
  (let
    ((campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found)))
    (asserts! (is-eq (get charity campaign) tx-sender) err-unauthorized)
    (map-set impact-reports { campaign-id: campaign-id }
      { beneficiaries-helped: beneficiaries-helped, impact-description: impact-description, 
        metrics: metrics, reported-at: block-height, verified: false }
    )
    (map-set campaigns { campaign-id: campaign-id }
      (merge campaign { beneficiaries: beneficiaries-helped })
    )
    (ok true)
  )
)
(define-public (verify-impact-report (campaign-id uint))
  (let
    ((report (unwrap! (map-get? impact-reports { campaign-id: campaign-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set impact-reports { campaign-id: campaign-id }
      (merge report { verified: true })
    )
    (ok true)
  )
)
(define-public (close-campaign (campaign-id uint))
  (let
    ((campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found)))
    (asserts! (is-eq (get charity campaign) tx-sender) err-unauthorized)
    (map-set campaigns { campaign-id: campaign-id }
      (merge campaign { status: "completed" })
    )
    (ok true)
  )
)
(begin
  (var-set donation-counter u0)
  (var-set campaign-counter u0)
)
