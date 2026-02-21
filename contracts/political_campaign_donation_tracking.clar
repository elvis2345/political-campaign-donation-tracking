;; title: political_campaign_donation_tracking
;; version: 1.0.0
;; summary: Smart contract for Political Campaign Donation Tracking

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-NOT-FOUND (err u2))
(define-constant ERR-INVALID-AMOUNT (err u3))
(define-constant ERR-CAMPAIGN-CLOSED (err u4))
(define-constant ERR-DUPLICATE-DONATION (err u5))
(define-constant ERR-LIMIT-EXCEEDED (err u6))

;; Data structures
(define-map campaigns
  { campaign-id: uint }
  {
    campaign-name: (string-ascii 128),
    candidate-name: (string-ascii 128),
    campaign-manager: principal,
    total-raised: uint,
    donation-limit: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool
  }
)

(define-map donations
  { donation-id: uint }
  {
    campaign-id: uint,
    donor: principal,
    amount: uint,
    donation-block: uint,
    donation-reason: (string-ascii 256)
  }
)

(define-map campaign-donor-map
  { campaign-id: uint, donor: principal }
  { donation-count: uint, total-donated: uint }
)

(define-map campaign-whitelist
  { campaign-id: uint, donor: principal }
  { is-whitelisted: bool }
)

;; State variables
(define-data-var campaign-counter uint u0)
(define-data-var donation-counter uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var max-donation-per-person uint u500000)

;; Create a new political campaign
(define-public (create-campaign (campaign-name (string-ascii 128)) (candidate-name (string-ascii 128)) (donation-limit uint) (campaign-duration uint))
  (let
    (
      (campaign-id (+ (var-get campaign-counter) u1))
      (start-block burn-block-height)
      (end-block (+ burn-block-height campaign-duration))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> donation-limit u0) ERR-INVALID-AMOUNT)
    (map-insert campaigns
      { campaign-id: campaign-id }
      {
        campaign-name: campaign-name,
        candidate-name: candidate-name,
        campaign-manager: tx-sender,
        total-raised: u0,
        donation-limit: donation-limit,
        start-block: start-block,
        end-block: end-block,
        is-active: true
      }
    )
    (var-set campaign-counter campaign-id)
    (ok campaign-id)
  )
)

;; Add donor to campaign whitelist
(define-public (whitelist-donor (campaign-id uint) (donor principal))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
    )
    (asserts! (is-some campaign) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-manager (unwrap! campaign ERR-NOT-FOUND))) ERR-UNAUTHORIZED)
    (map-insert campaign-whitelist
      { campaign-id: campaign-id, donor: donor }
      { is-whitelisted: true }
    )
    (ok true)
  )
)

;; Make a donation to a campaign
(define-public (donate-to-campaign (campaign-id uint) (amount uint) (reason (string-ascii 256)))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
      (donation-id (+ (var-get donation-counter) u1))
      (donor-record (map-get? campaign-donor-map { campaign-id: campaign-id, donor: tx-sender }))
      (is-whitelisted (map-get? campaign-whitelist { campaign-id: campaign-id, donor: tx-sender }))
      (current-total-raised (get total-raised (unwrap! campaign ERR-NOT-FOUND)))
    )
    (asserts! (is-some campaign) ERR-NOT-FOUND)
    (asserts! (get is-active (unwrap! campaign ERR-NOT-FOUND)) ERR-CAMPAIGN-CLOSED)
    (asserts! (< burn-block-height (get end-block (unwrap! campaign ERR-NOT-FOUND))) ERR-CAMPAIGN-CLOSED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= (+ current-total-raised amount) (get donation-limit (unwrap! campaign ERR-NOT-FOUND))) ERR-LIMIT-EXCEEDED)
    (asserts! (is-some is-whitelisted) ERR-UNAUTHORIZED)
    
    (let ((donor-total (if (is-some donor-record)
                           (+ (get total-donated (unwrap! donor-record ERR-NOT-FOUND)) amount)
                           amount)))
      (asserts! (<= donor-total (var-get max-donation-per-person)) ERR-LIMIT-EXCEEDED)
      
      (map-insert donations
        { donation-id: donation-id }
        {
          campaign-id: campaign-id,
          donor: tx-sender,
          amount: amount,
          donation-block: burn-block-height,
          donation-reason: reason
        }
      )
      
      (if (is-some donor-record)
        (map-set campaign-donor-map
          { campaign-id: campaign-id, donor: tx-sender }
          {
            donation-count: (+ (get donation-count (unwrap! donor-record ERR-NOT-FOUND)) u1),
            total-donated: donor-total
          }
        )
        (map-insert campaign-donor-map
          { campaign-id: campaign-id, donor: tx-sender }
          { donation-count: u1, total-donated: amount }
        )
      )
      
      (map-set campaigns
        { campaign-id: campaign-id }
        (merge (unwrap! campaign ERR-NOT-FOUND) { total-raised: (+ current-total-raised amount) })
      )
      
      (var-set donation-counter donation-id)
      (ok donation-id)
    )
  )
)

;; Close a campaign
(define-public (close-campaign (campaign-id uint))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
    )
    (asserts! (is-some campaign) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-manager (unwrap! campaign ERR-NOT-FOUND))) ERR-UNAUTHORIZED)
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge (unwrap! campaign ERR-NOT-FOUND) { is-active: false })
    )
    (ok true)
  )
)

;; Query campaign details
(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

;; Query donation details
(define-read-only (get-donation (donation-id uint))
  (map-get? donations { donation-id: donation-id })
)

;; Query donor's total contributions to a campaign
(define-read-only (get-donor-contribution (campaign-id uint) (donor principal))
  (map-get? campaign-donor-map { campaign-id: campaign-id, donor: donor })
)

;; Query campaign total raised
(define-read-only (get-campaign-total-raised (campaign-id uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (ok (get total-raised campaign))
    (err ERR-NOT-FOUND)
  )
)

;; Query if donor is whitelisted for campaign
(define-read-only (get-donor-whitelist-status (campaign-id uint) (donor principal))
  (match (map-get? campaign-whitelist { campaign-id: campaign-id, donor: donor })
    whitelist-entry (ok (get is-whitelisted whitelist-entry))
    (err ERR-NOT-FOUND)
  )
)
