;; Roommate Expense Tracker - Main Contract
;; Handles expense logging, splitting calculations, and roommate management

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-EXPENSE-NOT-FOUND (err u104))
(define-constant ERR-INVALID-SPLIT (err u105))
(define-constant ERR-HOUSEHOLD-NOT-FOUND (err u106))

;; Data Variables
(define-data-var next-household-id uint u1)
(define-data-var next-expense-id uint u1)

;; Data Maps
(define-map households
    uint
    {
        name: (string-ascii 50),
        created-by: principal,
        created-at: uint,
        active-members: (list 10 principal)
    }
)

(define-map household-members
    {household-id: uint, member: principal}
    {
        joined-at: uint,
        display-name: (string-ascii 30),
        is-active: bool
    }
)

(define-map expenses
    uint
    {
        household-id: uint,
        description: (string-ascii 100),
        amount: uint,
        paid-by: principal,
        category: (string-ascii 20),
        created-at: uint,
        split-method: (string-ascii 10), ;; "equal", "custom"
        participants: (list 10 principal)
    }
)

(define-map expense-splits
    {expense-id: uint, member: principal}
    {
        amount-owed: uint,
        amount-paid: uint,
        is-settled: bool
    }
)

(define-map user-households principal (list 5 uint))

;; Private Functions
(define-private (is-household-member (household-id uint) (member principal))
    (is-some (map-get? household-members {household-id: household-id, member: member}))
)

(define-private (calculate-equal-split (total-amount uint) (participant-count uint))
    (/ total-amount participant-count)
)

(define-private (add-member-to-household-list (household-id uint) (new-member principal))
    (let (
        (household-data (unwrap! (map-get? households household-id) (err u404)))
        (current-members (get active-members household-data))
    )
        (if (< (len current-members) u10)
            (begin
                (map-set households household-id
                    (merge household-data {active-members: (unwrap! (as-max-len? (append current-members new-member) u10) (err u500))}))
                (ok true)
            )
            (err u500) ;; Too many members
        )
    )
)

;; Public Functions

;; Create a new household
(define-public (create-household (name (string-ascii 50)))
    (let (
        (household-id (var-get next-household-id))
        (creator tx-sender)
        (current-block stacks-block-height)
    )
        (map-set households household-id {
            name: name,
            created-by: creator,
            created-at: current-block,
            active-members: (list creator)
        })
        (map-set household-members
            {household-id: household-id, member: creator}
            {
                joined-at: current-block,
                display-name: "Creator",
                is-active: true
            }
        )
        (map-set user-households creator
            (unwrap! (as-max-len? (append (default-to (list) (map-get? user-households creator)) household-id) u5) (err u500)))
        (var-set next-household-id (+ household-id u1))
        (ok household-id)
    )
)

;; Join an existing household
(define-public (join-household (household-id uint) (display-name (string-ascii 30)))
    (let (
        (member tx-sender)
        (current-block stacks-block-height)
    )
        (asserts! (is-some (map-get? households household-id)) ERR-HOUSEHOLD-NOT-FOUND)
        (asserts! (not (is-household-member household-id member)) ERR-ALREADY-MEMBER)

        (map-set household-members
            {household-id: household-id, member: member}
            {
                joined-at: current-block,
                display-name: display-name,
                is-active: true
            }
        )
        (try! (add-member-to-household-list household-id member))
        (map-set user-households member
            (unwrap! (as-max-len? (append (default-to (list) (map-get? user-households member)) household-id) u5) (err u500)))
        (ok true)
    )
)

;; Add a new expense with equal split
(define-public (add-expense
    (household-id uint)
    (description (string-ascii 100))
    (amount uint)
    (category (string-ascii 20))
    (participants (list 10 principal))
)
    (let (
        (expense-id (var-get next-expense-id))
        (payer tx-sender)
        (current-block stacks-block-height)
        (participant-count (len participants))
        (split-amount (calculate-equal-split amount participant-count))
    )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (is-household-member household-id payer) ERR-NOT-MEMBER)
        (asserts! (> participant-count u0) ERR-INVALID-SPLIT)

        ;; Create expense record
        (map-set expenses expense-id {
            household-id: household-id,
            description: description,
            amount: amount,
            paid-by: payer,
            category: category,
            created-at: current-block,
            split-method: "equal",
            participants: participants
        })

        ;; Create split records for each participant
        (fold create-splits-for-participant participants {expense-id: expense-id, split-amount: split-amount, payer: payer})

        (var-set next-expense-id (+ expense-id u1))
        (ok expense-id)
    )
)

;; Helper function to create expense splits using fold
(define-private (create-splits-for-participant (participant principal) (context {expense-id: uint, split-amount: uint, payer: principal}))
    (begin
        (map-set expense-splits
            {expense-id: (get expense-id context), member: participant}
            {
                amount-owed: (get split-amount context),
                amount-paid: (if (is-eq participant (get payer context)) (get split-amount context) u0),
                is-settled: (is-eq participant (get payer context))
            }
        )
        context ;; Return context for fold continuation
    )
)

;; Record a payment towards an expense
(define-public (record-payment (expense-id uint) (amount uint))
    (let (
        (payer tx-sender)
        (split-key {expense-id: expense-id, member: payer})
        (split-data (unwrap! (map-get? expense-splits split-key) ERR-EXPENSE-NOT-FOUND))
        (current-paid (get amount-paid split-data))
        (amount-owed (get amount-owed split-data))
        (new-paid (+ current-paid amount))
    )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (<= new-paid amount-owed) ERR-INVALID-AMOUNT)

        (map-set expense-splits split-key
            (merge split-data {
                amount-paid: new-paid,
                is-settled: (is-eq new-paid amount-owed)
            })
        )
        (ok true)
    )
)

;; Read-only Functions

;; Get household information
(define-read-only (get-household (household-id uint))
    (map-get? households household-id)
)

;; Get household members
(define-read-only (get-household-member (household-id uint) (member principal))
    (map-get? household-members {household-id: household-id, member: member})
)

;; Get expense details
(define-read-only (get-expense (expense-id uint))
    (map-get? expenses expense-id)
)

;; Get expense split for a member
(define-read-only (get-expense-split (expense-id uint) (member principal))
    (map-get? expense-splits {expense-id: expense-id, member: member})
)

;; Get user's households
(define-read-only (get-user-households (user principal))
    (default-to (list) (map-get? user-households user))
)

;; Get member balance for a household (simplified - amount owed vs amount paid)
(define-read-only (get-member-balance (household-id uint) (member principal))
    (ok {
        household-id: household-id,
        member: member,
        total-owed: u0, ;; Would need to iterate through expenses
        total-paid: u0,
        balance: 0 ;; Positive means they owe money, negative means they're owed money
    })
)

;; Check if user is authorized for household operations
(define-read-only (is-authorized (household-id uint) (user principal))
    (is-household-member household-id user)
)
