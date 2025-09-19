;; insurance-payout
;; Automated insurance claim processing and payouts

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_POLICY (err u201))
(define-constant ERR_CLAIM_EXISTS (err u202))
(define-constant ERR_INSUFFICIENT_FUNDS (err u203))

;; data vars
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-policies uint u0)
(define-data-var total-claims uint u0)

;; data maps
(define-map insurance-policies
    { policy-id: uint }
    {
        policyholder: principal,
        location: (string-ascii 128),
        coverage-amount: uint,
        premium-paid: uint,
        policy-type: (string-ascii 64),
        start-block: uint,
        end-block: uint,
        is-active: bool
    }
)

(define-map claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        claim-amount: uint,
        weather-trigger: (string-ascii 128),
        submitted-at: uint,
        processed-at: uint,
        status: uint, ;; 0=pending, 1=approved, 2=denied, 3=paid
        payout-amount: uint
    }
)

;; public functions

;; Create insurance policy
(define-public (create-policy
    (location (string-ascii 128))
    (coverage-amount uint)
    (premium uint)
    (policy-type (string-ascii 64))
    (duration-blocks uint)
)
    (let (
        (policy-id (var-get next-policy-id))
        (current-block u1)
        (end-block (+ current-block duration-blocks))
    )
        (asserts! (> coverage-amount u0) ERR_INVALID_POLICY)
        (asserts! (> premium u0) ERR_INVALID_POLICY)
        (asserts! (> duration-blocks u0) ERR_INVALID_POLICY)
        
        (map-set insurance-policies { policy-id: policy-id }
            {
                policyholder: tx-sender,
                location: location,
                coverage-amount: coverage-amount,
                premium-paid: premium,
                policy-type: policy-type,
                start-block: current-block,
                end-block: end-block,
                is-active: true
            }
        )
        
        (var-set next-policy-id (+ policy-id u1))
        (var-set total-policies (+ (var-get total-policies) u1))
        
        (ok policy-id)
    )
)

;; Submit insurance claim
(define-public (submit-claim
    (policy-id uint)
    (claim-amount uint)
    (weather-trigger (string-ascii 128))
)
    (let (
        (claim-id (var-get next-claim-id))
        (policy-data (unwrap! (map-get? insurance-policies { policy-id: policy-id }) ERR_INVALID_POLICY))
    )
        (asserts! (is-eq tx-sender (get policyholder policy-data)) ERR_UNAUTHORIZED)
        (asserts! (get is-active policy-data) ERR_INVALID_POLICY)
        (asserts! (> claim-amount u0) ERR_INVALID_POLICY)
        
        (map-set claims { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: tx-sender,
                claim-amount: claim-amount,
                weather-trigger: weather-trigger,
                submitted-at: u1,
                processed-at: u0,
                status: u0,
                payout-amount: u0
            }
        )
        
        (var-set next-claim-id (+ claim-id u1))
        (var-set total-claims (+ (var-get total-claims) u1))
        
        (ok claim-id)
    )
)

;; Process claim (admin function)
(define-public (process-claim (claim-id uint) (approved bool) (payout-amount uint))
    (let (
        (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR_INVALID_POLICY))
        (new-status (if approved u1 u2))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status claim-data) u0) ERR_CLAIM_EXISTS)
        
        (map-set claims { claim-id: claim-id }
            (merge claim-data {
                processed-at: u1,
                status: new-status,
                payout-amount: (if approved payout-amount u0)
            })
        )
        
        (ok new-status)
    )
)

;; Get policy information
(define-read-only (get-policy-info (policy-id uint))
    (map-get? insurance-policies { policy-id: policy-id })
)

;; Get claim information
(define-read-only (get-claim-info (claim-id uint))
    (map-get? claims { claim-id: claim-id })
)

;; Get platform statistics
(define-read-only (get-insurance-stats)
    {
        total-policies: (var-get total-policies),
        total-claims: (var-get total-claims),
        next-policy-id: (var-get next-policy-id),
        next-claim-id: (var-get next-claim-id)
    }
)
