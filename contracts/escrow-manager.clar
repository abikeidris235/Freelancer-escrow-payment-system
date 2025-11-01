;; Escrow Manager Contract
;; Milestone-based freelance payment system

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-APPROVED (err u104))

(define-data-var project-nonce uint u0)
(define-data-var milestone-nonce uint u0)

(define-map projects
    { project-id: uint }
    {
        client: principal,
        freelancer: principal,
        total-amount: uint,
        paid-amount: uint,
        status: (string-ascii 20),
        created-at: uint
    }
)

(define-map milestones
    { milestone-id: uint }
    {
        project-id: uint,
        amount: uint,
        description: (string-ascii 200),
        status: (string-ascii 20),
        approved-by-client: bool,
        completed-at: (optional uint),
        paid-at: (optional uint)
    }
)

(define-map escrow-balances
    { project-id: uint }
    { balance: uint }
)

(define-map disputes
    { project-id: uint }
    {
        raised-by: principal,
        reason: (string-ascii 300),
        status: (string-ascii 20),
        raised-at: uint,
        resolved-at: (optional uint)
    }
)

(define-read-only (get-project (project-id uint))
    (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (milestone-id uint))
    (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-escrow-balance (project-id uint))
    (default-to u0 (get balance (map-get? escrow-balances { project-id: project-id })))
)

(define-read-only (get-dispute (project-id uint))
    (map-get? disputes { project-id: project-id })
)

(define-public (create-project (freelancer principal) (total-amount uint))
    (let
        (
            (new-project-id (+ (var-get project-nonce) u1))
        )
        (map-set projects
            { project-id: new-project-id }
            {
                client: tx-sender,
                freelancer: freelancer,
                total-amount: total-amount,
                paid-amount: u0,
                status: "active",
                created-at: block-height
            }
        )
        (map-set escrow-balances
            { project-id: new-project-id }
            { balance: u0 }
        )
        (var-set project-nonce new-project-id)
        (ok new-project-id)
    )
)

(define-public (create-milestone (project-id uint) (amount uint) (description (string-ascii 200)))
    (let
        (
            (project (unwrap! (get-project project-id) ERR-NOT-FOUND))
            (new-milestone-id (+ (var-get milestone-nonce) u1))
        )
        (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
        (map-set milestones
            { milestone-id: new-milestone-id }
            {
                project-id: project-id,
                amount: amount,
                description: description,
                status: "pending",
                approved-by-client: false,
                completed-at: none,
                paid-at: none
            }
        )
        (var-set milestone-nonce new-milestone-id)
        (ok new-milestone-id)
    )
)

(define-public (fund-escrow (project-id uint) (amount uint))
    (let
        (
            (project (unwrap! (get-project project-id) ERR-NOT-FOUND))
            (current-balance (get-escrow-balance project-id))
        )
        (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set escrow-balances
            { project-id: project-id }
            { balance: (+ current-balance amount) }
        )
        (ok true)
    )
)

(define-public (submit-milestone (milestone-id uint))
    (let
        (
            (milestone (unwrap! (get-milestone milestone-id) ERR-NOT-FOUND))
            (project (unwrap! (get-project (get project-id milestone)) ERR-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get freelancer project)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATUS)
        (map-set milestones
            { milestone-id: milestone-id }
            (merge milestone { status: "submitted", completed-at: (some block-height) })
        )
        (ok true)
    )
)

(define-public (approve-milestone (milestone-id uint))
    (let
        (
            (milestone (unwrap! (get-milestone milestone-id) ERR-NOT-FOUND))
            (project (unwrap! (get-project (get project-id milestone)) ERR-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status milestone) "submitted") ERR-INVALID-STATUS)
        (map-set milestones
            { milestone-id: milestone-id }
            (merge milestone { status: "approved", approved-by-client: true })
        )
        (ok true)
    )
)

(define-public (release-payment (milestone-id uint))
    (let
        (
            (milestone (unwrap! (get-milestone milestone-id) ERR-NOT-FOUND))
            (project (unwrap! (get-project (get project-id milestone)) ERR-NOT-FOUND))
            (escrow-balance (get-escrow-balance (get project-id milestone)))
            (amount (get amount milestone))
        )
        (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status milestone) "approved") ERR-INVALID-STATUS)
        (asserts! (>= escrow-balance amount) ERR-INSUFFICIENT-FUNDS)
        
        (try! (as-contract (stx-transfer? amount tx-sender (get freelancer project))))
        
        (map-set escrow-balances
            { project-id: (get project-id milestone) }
            { balance: (- escrow-balance amount) }
        )
        (map-set milestones
            { milestone-id: milestone-id }
            (merge milestone { status: "paid", paid-at: (some block-height) })
        )
        (map-set projects
            { project-id: (get project-id milestone) }
            (merge project { paid-amount: (+ (get paid-amount project) amount) })
        )
        (ok true)
    )
)

(define-public (raise-dispute (project-id uint) (reason (string-ascii 300)))
    (let
        (
            (project (unwrap! (get-project project-id) ERR-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender (get client project)) (is-eq tx-sender (get freelancer project))) ERR-NOT-AUTHORIZED)
        (map-set disputes
            { project-id: project-id }
            {
                raised-by: tx-sender,
                reason: reason,
                status: "open",
                raised-at: block-height,
                resolved-at: none
            }
        )
        (map-set projects
            { project-id: project-id }
            (merge project { status: "disputed" })
        )
        (ok true)
    )
)

(define-public (resolve-dispute (project-id uint) (refund-to-client uint))
    (let
        (
            (project (unwrap! (get-project project-id) ERR-NOT-FOUND))
            (dispute (unwrap! (get-dispute project-id) ERR-NOT-FOUND))
            (escrow-balance (get-escrow-balance project-id))
            (to-freelancer (- escrow-balance refund-to-client))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) "open") ERR-INVALID-STATUS)
        
        (if (> refund-to-client u0)
            (try! (as-contract (stx-transfer? refund-to-client tx-sender (get client project))))
            true
        )
        (if (> to-freelancer u0)
            (try! (as-contract (stx-transfer? to-freelancer tx-sender (get freelancer project))))
            true
        )
        
        (map-set escrow-balances
            { project-id: project-id }
            { balance: u0 }
        )
        (map-set disputes
            { project-id: project-id }
            (merge dispute { status: "resolved", resolved-at: (some block-height) })
        )
        (map-set projects
            { project-id: project-id }
            (merge project { status: "completed" })
        )
        (ok true)
    )
)

(define-public (cancel-project (project-id uint))
    (let
        (
            (project (unwrap! (get-project project-id) ERR-NOT-FOUND))
            (escrow-balance (get-escrow-balance project-id))
        )
        (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status project) "active") ERR-INVALID-STATUS)
        
        (if (> escrow-balance u0)
            (try! (as-contract (stx-transfer? escrow-balance tx-sender (get client project))))
            true
        )
        
        (map-set escrow-balances
            { project-id: project-id }
            { balance: u0 }
        )
        (map-set projects
            { project-id: project-id }
            (merge project { status: "cancelled" })
        )
        (ok true)
    )
)


;; title: escrow-manager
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

