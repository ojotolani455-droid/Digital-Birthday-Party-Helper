
;; Core party planning and coordination system

;; Data structures
(define-map parties
  { party-id: uint }
  {
    host: principal,
    child-name: (string-ascii 50),
    date: uint,
    venue: (string-ascii 100),
    entertainment: (string-ascii 100),
    total-cost: uint,
    participants: (list 20 principal),
    status: (string-ascii 20)
  }
)

(define-map party-expenses
  { party-id: uint, expense-id: uint }
  {
    description: (string-ascii 100),
    amount: uint,
    paid-by: principal,
    split-among: (list 20 principal)
  }
)

(define-map cleanup-tasks
  { party-id: uint, task-id: uint }
  {
    description: (string-ascii 100),
    assigned-to: principal,
    completed: bool
  }
)

;; Counters
(define-data-var party-counter uint u0)
(define-data-var expense-counter uint u0)
(define-data-var task-counter uint u0)

;; Constants
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-PARAMS (err u400))

;; Create new party
(define-public (create-party
    (child-name (string-ascii 50))
    (date uint)
    (venue (string-ascii 100))
    (entertainment (string-ascii 100)))
  (let ((party-id (+ (var-get party-counter) u1)))
    (map-set parties
      { party-id: party-id }
      {
        host: tx-sender,
        child-name: child-name,
        date: date,
        venue: venue,
        entertainment: entertainment,
        total-cost: u0,
        participants: (list tx-sender),
        status: "planning"
      }
    )
    (var-set party-counter party-id)
    (ok party-id)
  )
)

;; Join party as participant
(define-public (join-party (party-id uint))
  (match (map-get? parties { party-id: party-id })
    party-data
    (let ((current-participants (get participants party-data)))
      (if (is-none (index-of current-participants tx-sender))
        (map-set parties
          { party-id: party-id }
          (merge party-data { participants: (unwrap! (as-max-len? (append current-participants tx-sender) u20) ERR-INVALID-PARAMS) })
        )
        false
      )
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

;; Add expense with cost splitting
(define-public (add-expense
    (party-id uint)
    (description (string-ascii 100))
    (amount uint)
    (split-among (list 20 principal)))
  (match (map-get? parties { party-id: party-id })
    party-data
    (let ((expense-id (+ (var-get expense-counter) u1)))
      (map-set party-expenses
        { party-id: party-id, expense-id: expense-id }
        {
          description: description,
          amount: amount,
          paid-by: tx-sender,
          split-among: split-among
        }
      )
      (map-set parties
        { party-id: party-id }
        (merge party-data { total-cost: (+ (get total-cost party-data) amount) })
      )
      (var-set expense-counter expense-id)
      (ok expense-id)
    )
    ERR-NOT-FOUND
  )
)

;; Add cleanup task
(define-public (add-cleanup-task
    (party-id uint)
    (description (string-ascii 100))
    (assigned-to principal))
  (match (map-get? parties { party-id: party-id })
    party-data
    (if (is-eq (get host party-data) tx-sender)
      (let ((task-id (+ (var-get task-counter) u1)))
        (map-set cleanup-tasks
          { party-id: party-id, task-id: task-id }
          {
            description: description,
            assigned-to: assigned-to,
            completed: false
          }
        )
        (var-set task-counter task-id)
        (ok task-id)
      )
      ERR-NOT-AUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

;; Complete cleanup task
(define-public (complete-task (party-id uint) (task-id uint))
  (match (map-get? cleanup-tasks { party-id: party-id, task-id: task-id })
    task-data
    (if (is-eq (get assigned-to task-data) tx-sender)
      (begin
        (map-set cleanup-tasks
          { party-id: party-id, task-id: task-id }
          (merge task-data { completed: true })
        )
        (ok true)
      )
      ERR-NOT-AUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

;; Read-only functions
(define-read-only (get-party (party-id uint))
  (map-get? parties { party-id: party-id })
)

(define-read-only (get-expense (party-id uint) (expense-id uint))
  (map-get? party-expenses { party-id: party-id, expense-id: expense-id })
)

(define-read-only (get-cleanup-task (party-id uint) (task-id uint))
  (map-get? cleanup-tasks { party-id: party-id, task-id: task-id })
)

(define-read-only (calculate-split-cost (party-id uint) (expense-id uint))
  (match (map-get? party-expenses { party-id: party-id, expense-id: expense-id })
    expense-data
    (let ((split-count (len (get split-among expense-data))))
      (if (> split-count u0)
        (some (/ (get amount expense-data) split-count))
        none
      )
    )
    none
  )
)
