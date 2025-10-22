;; Government Grant Writing Funding Platform

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-map grant-opportunities
    uint
    {
        funding-agency: (string-ascii 100),
        program-name: (string-ascii 150),
        amount: uint,
        deadline: uint,
        status: (string-ascii 20),
        identified-by: principal,
        identified-at: uint
    }
)

(define-map grant-proposals
    uint
    {
        opportunity-id: uint,
        consultant: principal,
        narrative: (string-ascii 500),
        budget-amount: uint,
        submission-status: (string-ascii 20),
        created-at: uint,
        submitted-at: uint
    }
)

(define-map consultants principal bool)
(define-data-var opportunity-counter uint u0)
(define-data-var proposal-counter uint u0)

(define-read-only (get-opportunity (opp-id uint))
    (ok (map-get? grant-opportunities opp-id))
)

(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? grant-proposals proposal-id))
)

(define-read-only (is-registered-consultant (consultant principal))
    (default-to false (map-get? consultants consultant))
)

(define-public (register-consultant (consultant principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set consultants consultant true))
    )
)

(define-public (identify-opportunity
    (funding-agency (string-ascii 100))
    (program-name (string-ascii 150))
    (amount uint)
    (deadline uint))
    (let
        (
            (opp-id (+ (var-get opportunity-counter) u1))
        )
        (asserts! (is-registered-consultant tx-sender) err-unauthorized)
        (map-set grant-opportunities opp-id {
            funding-agency: funding-agency,
            program-name: program-name,
            amount: amount,
            deadline: deadline,
            status: "active",
            identified-by: tx-sender,
            identified-at: stacks-block-height
        })
        (var-set opportunity-counter opp-id)
        (ok opp-id)
    )
)

(define-public (develop-proposal
    (opportunity-id uint)
    (narrative (string-ascii 500))
    (budget-amount uint))
    (let
        (
            (opp (unwrap! (map-get? grant-opportunities opportunity-id) err-not-found))
            (proposal-id (+ (var-get proposal-counter) u1))
        )
        (asserts! (is-registered-consultant tx-sender) err-unauthorized)
        (asserts! (is-eq (get status opp) "active") err-invalid-status)
        (map-set grant-proposals proposal-id {
            opportunity-id: opportunity-id,
            consultant: tx-sender,
            narrative: narrative,
            budget-amount: budget-amount,
            submission-status: "draft",
            created-at: stacks-block-height,
            submitted-at: u0
        })
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

(define-public (submit-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? grant-proposals proposal-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get consultant proposal)) err-unauthorized)
        (asserts! (is-eq (get submission-status proposal) "draft") err-invalid-status)
        (ok (map-set grant-proposals proposal-id (merge proposal {
            submission-status: "submitted",
            submitted-at: stacks-block-height
        })))
    )
)

(define-public (update-budget (proposal-id uint) (new-budget uint))
    (let
        (
            (proposal (unwrap! (map-get? grant-proposals proposal-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get consultant proposal)) err-unauthorized)
        (asserts! (is-eq (get submission-status proposal) "draft") err-invalid-status)
        (ok (map-set grant-proposals proposal-id (merge proposal {budget-amount: new-budget})))
    )
)

(define-public (close-opportunity (opp-id uint))
    (let
        (
            (opp (unwrap! (map-get? grant-opportunities opp-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get identified-by opp)) err-unauthorized)
        (ok (map-set grant-opportunities opp-id (merge opp {status: "closed"})))
    )
)

