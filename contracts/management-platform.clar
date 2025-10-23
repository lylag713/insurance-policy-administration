(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-map policies
  { policy-id: uint }
  {
    policyholder: principal,
    policy-type: (string-ascii 50),
    premium: uint,
    coverage-amount: uint,
    status: (string-ascii 20),
    issue-date: uint,
    expiration-date: uint
  }
)

(define-map endorsements
  { policy-id: uint, endorsement-id: uint }
  {
    change-type: (string-ascii 50),
    effective-date: uint,
    premium-adjustment: int,
    processed-by: principal
  }
)

(define-map renewals
  { policy-id: uint }
  {
    renewal-date: uint,
    new-premium: uint,
    new-expiration: uint,
    renewed: bool
  }
)

(define-data-var policy-nonce uint u0)
(define-data-var endorsement-nonce uint u0)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-endorsement (policy-id uint) (endorsement-id uint))
  (map-get? endorsements { policy-id: policy-id, endorsement-id: endorsement-id })
)

(define-read-only (get-renewal-info (policy-id uint))
  (map-get? renewals { policy-id: policy-id })
)

(define-public (issue-policy (policyholder principal) (policy-type (string-ascii 50)) (premium uint) (coverage-amount uint) (issue-date uint) (expiration-date uint))
  (let
    (
      (new-id (+ (var-get policy-nonce) u1))
    )
    (map-set policies
      { policy-id: new-id }
      {
        policyholder: policyholder,
        policy-type: policy-type,
        premium: premium,
        coverage-amount: coverage-amount,
        status: "active",
        issue-date: issue-date,
        expiration-date: expiration-date
      }
    )
    (var-set policy-nonce new-id)
    (ok new-id)
  )
)

(define-public (process-endorsement (policy-id uint) (change-type (string-ascii 50)) (effective-date uint) (premium-adjustment int))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
      (new-id (+ (var-get endorsement-nonce) u1))
    )
    (map-set endorsements
      { policy-id: policy-id, endorsement-id: new-id }
      {
        change-type: change-type,
        effective-date: effective-date,
        premium-adjustment: premium-adjustment,
        processed-by: tx-sender
      }
    )
    (var-set endorsement-nonce new-id)
    (ok new-id)
  )
)

(define-public (setup-renewal (policy-id uint) (renewal-date uint) (new-premium uint) (new-expiration uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    )
    (map-set renewals
      { policy-id: policy-id }
      {
        renewal-date: renewal-date,
        new-premium: new-premium,
        new-expiration: new-expiration,
        renewed: false
      }
    )
    (ok true)
  )
)

(define-public (complete-renewal (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
      (renewal (unwrap! (map-get? renewals { policy-id: policy-id }) err-not-found))
    )
    (map-set renewals
      { policy-id: policy-id }
      (merge renewal { renewed: true })
    )
    (map-set policies
      { policy-id: policy-id }
      (merge policy { premium: (get new-premium renewal), expiration-date: (get new-expiration renewal) })
    )
    (ok true)
  )
)

(define-public (cancel-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (map-set policies
      { policy-id: policy-id }
      (merge policy { status: "cancelled" })
    )
    (ok true)
  )
)

