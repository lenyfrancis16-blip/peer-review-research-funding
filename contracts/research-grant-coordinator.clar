;; Research Grant Coordinator
;; Peer-reviewed research funding with milestone verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-reviewed (err u104))
(define-constant err-not-approved (err u105))
(define-constant err-milestone-incomplete (err u106))
(define-constant err-insufficient-reviews (err u107))

;; Data Variables
(define-data-var grant-nonce uint u0)
(define-data-var review-nonce uint u0)

;; Grant status
(define-constant status-submitted u1)
(define-constant status-under-review u2)
(define-constant status-approved u3)
(define-constant status-active u4)
(define-constant status-completed u5)
(define-constant status-rejected u6)

;; Data Maps

(define-map grants
    uint
    {
        researcher: principal,
        title: (string-ascii 256),
        amount: uint,
        status: uint,
        submitted-at: uint,
        milestone-count: uint,
        completed-milestones: uint,
        total-reviews: uint,
        approval-count: uint,
        data-published: bool
    }
)

(define-map milestones
    { grant-id: uint, milestone-id: uint }
    {
        description: (string-ascii 256),
        amount: uint,
        completed: bool,
        verified: bool,
        data-hash: (optional (string-ascii 64))
    }
)

(define-map reviews
    { grant-id: uint, reviewer: principal }
    {
        score: uint,
        approved: bool,
        comment: (string-ascii 256),
        reviewed-at: uint
    }
)

(define-map grant-balances
    uint
    uint
)

(define-map research-outputs
    { grant-id: uint, output-id: uint }
    {
        description: (string-ascii 256),
        data-location: (string-ascii 256),
        published-at: uint,
        reproducible: bool
    }
)

;; Read-only functions

(define-read-only (get-grant (grant-id uint))
    (map-get? grants grant-id)
)

(define-read-only (get-milestone (grant-id uint) (milestone-id uint))
    (map-get? milestones { grant-id: grant-id, milestone-id: milestone-id })
)

(define-read-only (get-review (grant-id uint) (reviewer principal))
    (map-get? reviews { grant-id: grant-id, reviewer: reviewer })
)

(define-read-only (get-grant-balance (grant-id uint))
    (default-to u0 (map-get? grant-balances grant-id))
)

(define-read-only (get-research-output (grant-id uint) (output-id uint))
    (map-get? research-outputs { grant-id: grant-id, output-id: output-id })
)

;; Private functions

(define-private (increment-grant-nonce)
    (let ((current (var-get grant-nonce)))
        (var-set grant-nonce (+ current u1))
        current
    )
)

;; Public functions

;; Submit grant application
(define-public (submit-grant
    (title (string-ascii 256))
    (amount uint)
    (milestone-count uint)
)
    (let
        (
            (grant-id (increment-grant-nonce))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (> milestone-count u0) err-invalid-amount)
        
        (map-set grants grant-id {
            researcher: tx-sender,
            title: title,
            amount: amount,
            status: status-submitted,
            submitted-at: stacks-block-height,
            milestone-count: milestone-count,
            completed-milestones: u0,
            total-reviews: u0,
            approval-count: u0,
            data-published: false
        })
        
        (map-set grant-balances grant-id u0)
        
        (ok grant-id)
    )
)

;; Submit peer review
(define-public (submit-review
    (grant-id uint)
    (score uint)
    (approved bool)
    (comment (string-ascii 256))
)
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
            (existing-review (map-get? reviews { grant-id: grant-id, reviewer: tx-sender }))
        )
        (asserts! (is-none existing-review) err-already-reviewed)
        (asserts! (and (>= score u1) (<= score u10)) err-invalid-amount)
        
        (map-set reviews
            { grant-id: grant-id, reviewer: tx-sender }
            {
                score: score,
                approved: approved,
                comment: comment,
                reviewed-at: stacks-block-height
            }
        )
        
        (map-set grants grant-id
            (merge grant {
                total-reviews: (+ (get total-reviews grant) u1),
                approval-count: (if approved
                    (+ (get approval-count grant) u1)
                    (get approval-count grant)
                ),
                status: status-under-review
            })
        )
        
        (ok true)
    )
)

;; Approve grant (after sufficient reviews)
(define-public (approve-grant (grant-id uint))
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (>= (get total-reviews grant) u3) err-insufficient-reviews)
        (asserts! (>= (get approval-count grant) u2) err-not-approved)
        
        (map-set grants grant-id
            (merge grant { status: status-approved })
        )
        
        (ok true)
    )
)

;; Fund approved grant
(define-public (fund-grant (grant-id uint))
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
        )
        (asserts! (is-eq (get status grant) status-approved) err-not-approved)
        
        (try! (stx-transfer? (get amount grant) tx-sender (as-contract tx-sender)))
        
        (map-set grant-balances grant-id (get amount grant))
        (map-set grants grant-id (merge grant { status: status-active }))
        
        (ok true)
    )
)

;; Submit milestone
(define-public (submit-milestone
    (grant-id uint)
    (milestone-id uint)
    (description (string-ascii 256))
    (data-hash (string-ascii 64))
)
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
        )
        (asserts! (is-eq (get researcher grant) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status grant) status-active) err-not-approved)
        
        (map-set milestones
            { grant-id: grant-id, milestone-id: milestone-id }
            {
                description: description,
                amount: (/ (get amount grant) (get milestone-count grant)),
                completed: true,
                verified: false,
                data-hash: (some data-hash)
            }
        )
        
        (ok true)
    )
)

;; Verify milestone and release funds
(define-public (verify-milestone (grant-id uint) (milestone-id uint))
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
            (milestone (unwrap! (map-get? milestones { grant-id: grant-id, milestone-id: milestone-id }) err-not-found))
            (payment (get amount milestone))
        )
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (get completed milestone) err-milestone-incomplete)
        
        (try! (as-contract (stx-transfer? payment tx-sender (get researcher grant))))
        
        (map-set milestones
            { grant-id: grant-id, milestone-id: milestone-id }
            (merge milestone { verified: true })
        )
        
        (let ((new-completed (+ (get completed-milestones grant) u1)))
            (map-set grants grant-id
                (merge grant {
                    completed-milestones: new-completed,
                    status: (if (is-eq new-completed (get milestone-count grant))
                        status-completed
                        status-active
                    )
                })
            )
        )
        
        (map-set grant-balances grant-id (- (get-grant-balance grant-id) payment))
        
        (ok true)
    )
)

;; Publish research output
(define-public (publish-output
    (grant-id uint)
    (output-id uint)
    (description (string-ascii 256))
    (data-location (string-ascii 256))
    (reproducible bool)
)
    (let
        (
            (grant (unwrap! (map-get? grants grant-id) err-not-found))
        )
        (asserts! (is-eq (get researcher grant) tx-sender) err-unauthorized)
        
        (map-set research-outputs
            { grant-id: grant-id, output-id: output-id }
            {
                description: description,
                data-location: data-location,
                published-at: stacks-block-height,
                reproducible: reproducible
            }
        )
        
        (map-set grants grant-id
            (merge grant { data-published: true })
        )
        
        (ok true)
    )
)

;; title: research-grant-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

