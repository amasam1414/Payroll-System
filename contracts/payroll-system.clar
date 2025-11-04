(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EMPLOYEE_NOT_FOUND (err u101))
(define-constant ERR_EMPLOYEE_EXISTS (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_AMOUNT (err u104))
(define-constant ERR_PAYMENT_NOT_DUE (err u105))
(define-constant ERR_INVALID_FREQUENCY (err u106))
(define-constant ERR_EMPLOYEE_INACTIVE (err u107))
(define-constant ERR_MILESTONE_NOT_FOUND (err u108))
(define-constant ERR_MILESTONE_ALREADY_CLAIMED (err u109))
(define-constant ERR_MILESTONE_NOT_ACHIEVED (err u110))
(define-constant ERR_LEAVE_REQUEST_NOT_FOUND (err u111))
(define-constant ERR_LEAVE_ALREADY_PROCESSED (err u112))
(define-constant ERR_INSUFFICIENT_LEAVE_BALANCE (err u113))
(define-constant ERR_INVALID_LEAVE_TYPE (err u114))
(define-constant ERR_INVALID_DATE_RANGE (err u115))
(define-constant ERR_EXPENSE_NOT_FOUND (err u116))
(define-constant ERR_EXPENSE_ALREADY_PROCESSED (err u117))
(define-constant ERR_INVALID_EXPENSE_CATEGORY (err u118))
(define-constant ERR_EXPENSE_LIMIT_EXCEEDED (err u119))
(define-constant ERR_RECEIPT_HASH_EXISTS (err u120))
(define-constant ERR_OVERTIME_NOT_FOUND (err u121))
(define-constant ERR_OVERTIME_ALREADY_PAID (err u122))
(define-constant ERR_INVALID_OVERTIME_HOURS (err u123))
(define-constant ERR_INVALID_MULTIPLIER (err u124))
(define-constant ERR_PAUSED (err u125))

(define-map employees
  { employee: principal }
  {
    salary: uint,
    frequency: uint,
    last-payment: uint,
    total-paid: uint,
    active: bool
  }
)

(define-map company-funds
  { id: uint }
  { balance: uint }
)

(define-map milestones
  { employee: principal, milestone-id: uint }
  {
    description: (string-ascii 100),
    bonus-amount: uint,
    target-date: uint,
    achieved: bool,
    claimed: bool,
    achievement-date: uint
  }
)

(define-map leave-balances
  { employee: principal, leave-type: uint }
  {
    total-days: uint,
    used-days: uint,
    available-days: uint
  }
)

(define-map leave-requests
  { employee: principal, request-id: uint }
  {
    leave-type: uint,
    start-date: uint,
    end-date: uint,
    days-requested: uint,
    reason: (string-ascii 200),
    status: uint,
    requested-at: uint,
    processed-at: uint,
    is-paid: bool
  }
)

(define-map expense-categories
  { category-id: uint }
  {
    name: (string-ascii 50),
    monthly-limit: uint,
    requires-receipt: bool,
    active: bool
  }
)

(define-map expense-claims
  { employee: principal, claim-id: uint }
  {
    category-id: uint,
    amount: uint,
    description: (string-ascii 200),
    receipt-hash: (buff 32),
    expense-date: uint,
    submitted-at: uint,
    status: uint,
    processed-at: uint,
    approved-by: (optional principal),
    reimbursed: bool
  }
)

(define-map employee-expense-budgets
  { employee: principal, category-id: uint, month: uint }
  {
    spent-amount: uint,
    remaining-budget: uint
  }
)

(define-map overtime-records
  { employee: principal, overtime-id: uint }
  {
    hours-worked: uint,
    multiplier: uint,
    work-date: uint,
    description: (string-ascii 200),
    submitted-at: uint,
    approved: bool,
    paid: bool,
    amount-paid: uint
  }
)

(define-map employee-overtime-config
  { employee: principal }
  {
    hourly-rate: uint,
    default-multiplier: uint,
    total-overtime-hours: uint,
    total-overtime-paid: uint
  }
)

(define-data-var total-employees uint u0)
(define-data-var paused bool false)

(map-set company-funds { id: u0 } { balance: u0 })

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (get-company-balance)
  (default-to u0 (get balance (map-get? company-funds { id: u0 })))
)

(define-private (update-company-balance (new-balance uint))
  (map-set company-funds { id: u0 } { balance: new-balance })
)

(define-private (is-payment-due (employee principal))
  (match (map-get? employees { employee: employee })
    employee-data
    (let
      (
        (current-time stacks-block-height)
        (last-payment (get last-payment employee-data))
        (frequency (get frequency employee-data))
        (time-diff (- current-time last-payment))
      )
      (>= time-diff frequency)
    )
    false
  )
)

(define-public (deposit-funds (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (let
      (
        (current-balance (get-company-balance))
        (new-balance (+ current-balance amount))
      )
      (update-company-balance new-balance)
      (ok new-balance)
    )
  )
)

(define-public (add-employee (employee principal) (salary uint) (frequency uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> salary u0) ERR_INVALID_AMOUNT)
    (asserts! (> frequency u0) ERR_INVALID_FREQUENCY)
    (asserts! (is-none (map-get? employees { employee: employee })) ERR_EMPLOYEE_EXISTS)
    (let
      (
        (current-time stacks-block-height)
      )
      (map-set employees
        { employee: employee }
        {
          salary: salary,
          frequency: frequency,
          last-payment: current-time,
          total-paid: u0,
          active: true
        }
      )
      (var-set total-employees (+ (var-get total-employees) u1))
      (ok true)
    )
  )
)

(define-public (remove-employee (employee principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? employees { employee: employee })
      employee-data
      (begin
        (map-set employees
          { employee: employee }
          (merge employee-data { active: false })
        )
        (var-set total-employees (- (var-get total-employees) u1))
        (ok true)
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-public (update-employee-salary (employee principal) (new-salary uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> new-salary u0) ERR_INVALID_AMOUNT)
    (match (map-get? employees { employee: employee })
      employee-data
      (begin
        (asserts! (get active employee-data) ERR_EMPLOYEE_INACTIVE)
        (map-set employees
          { employee: employee }
          (merge employee-data { salary: new-salary })
        )
        (ok true)
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-public (update-employee-frequency (employee principal) (new-frequency uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> new-frequency u0) ERR_INVALID_FREQUENCY)
    (match (map-get? employees { employee: employee })
      employee-data
      (begin
        (asserts! (get active employee-data) ERR_EMPLOYEE_INACTIVE)
        (map-set employees
          { employee: employee }
          (merge employee-data { frequency: new-frequency })
        )
        (ok true)
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-public (process-payroll (employee principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? employees { employee: employee })
      employee-data
      (begin
        (asserts! (get active employee-data) ERR_EMPLOYEE_INACTIVE)
        (asserts! (is-payment-due employee) ERR_PAYMENT_NOT_DUE)
        (let
          (
            (salary (get salary employee-data))
            (current-balance (get-company-balance))
            (current-time stacks-block-height)
          )
          (asserts! (>= current-balance salary) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? salary tx-sender employee)))
          (map-set employees
            { employee: employee }
            (merge employee-data
              {
                last-payment: current-time,
                total-paid: (+ (get total-paid employee-data) salary)
              }
            )
          )
          (update-company-balance (- current-balance salary))
          (ok salary)
        )
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-public (employee-claim-payment)
  (begin
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? employees { employee: tx-sender })
      employee-data
      (begin
        (asserts! (get active employee-data) ERR_EMPLOYEE_INACTIVE)
        (asserts! (is-payment-due tx-sender) ERR_PAYMENT_NOT_DUE)
        (let
          (
            (salary (get salary employee-data))
            (current-balance (get-company-balance))
            (current-time stacks-block-height)
          )
          (asserts! (>= current-balance salary) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? salary tx-sender tx-sender)))
          (map-set employees
            { employee: tx-sender }
            (merge employee-data
              {
                last-payment: current-time,
                total-paid: (+ (get total-paid employee-data) salary)
              }
            )
          )
          (update-company-balance (- current-balance salary))
          (ok salary)
        )
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-public (withdraw-funds (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (let
      (
        (current-balance (get-company-balance))
      )
      (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
      (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
      (update-company-balance (- current-balance amount))
      (ok amount)
    )
  )
)

(define-read-only (get-employee-info (employee principal))
  (map-get? employees { employee: employee })
)

(define-read-only (get-company-funds)
  (get-company-balance)
)

(define-read-only (get-total-employees)
  (var-get total-employees)
)

(define-read-only (check-payment-due (employee principal))
  (is-payment-due employee)
)

(define-read-only (get-next-payment-time (employee principal))
  (match (map-get? employees { employee: employee })
    employee-data
    (some (+ (get last-payment employee-data) (get frequency employee-data)))
    none
  )
)

(define-read-only (calculate-total-monthly-payroll)
  (let
    (
      (total-active-employees (var-get total-employees))
    )
    total-active-employees
  )
)

(define-read-only (get-employee-payment-status (employee principal))
  (match (map-get? employees { employee: employee })
    employee-data
    (some {
      active: (get active employee-data),
      payment-due: (is-payment-due employee),
      next-payment: (+ (get last-payment employee-data) (get frequency employee-data)),
      total-earned: (get total-paid employee-data)
    })
    none
  )
)

(define-public (create-milestone (employee principal) (milestone-id uint) (description (string-ascii 100)) (bonus-amount uint) (target-date uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> bonus-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> target-date stacks-block-height) ERR_INVALID_AMOUNT)
    (asserts! (is-some (map-get? employees { employee: employee })) ERR_EMPLOYEE_NOT_FOUND)
    (asserts! (is-none (map-get? milestones { employee: employee, milestone-id: milestone-id })) ERR_MILESTONE_NOT_FOUND)
    (map-set milestones
      { employee: employee, milestone-id: milestone-id }
      {
        description: description,
        bonus-amount: bonus-amount,
        target-date: target-date,
        achieved: false,
        claimed: false,
        achievement-date: u0
      }
    )
    (ok true)
  )
)

(define-public (mark-milestone-achieved (employee principal) (milestone-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? milestones { employee: employee, milestone-id: milestone-id })
      milestone-data
      (begin
        (asserts! (not (get achieved milestone-data)) ERR_MILESTONE_ALREADY_CLAIMED)
        (map-set milestones
          { employee: employee, milestone-id: milestone-id }
          (merge milestone-data {
            achieved: true,
            achievement-date: stacks-block-height
          })
        )
        (ok true)
      )
      ERR_MILESTONE_NOT_FOUND
    )
  )
)

(define-public (claim-milestone-bonus (milestone-id uint))
  (begin
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? milestones { employee: tx-sender, milestone-id: milestone-id })
      milestone-data
      (begin
        (asserts! (get achieved milestone-data) ERR_MILESTONE_NOT_ACHIEVED)
        (asserts! (not (get claimed milestone-data)) ERR_MILESTONE_ALREADY_CLAIMED)
        (let
          (
            (bonus-amount (get bonus-amount milestone-data))
            (current-balance (get-company-balance))
          )
          (asserts! (>= current-balance bonus-amount) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? bonus-amount tx-sender tx-sender)))
          (map-set milestones
            { employee: tx-sender, milestone-id: milestone-id }
            (merge milestone-data { claimed: true })
          )
          (update-company-balance (- current-balance bonus-amount))
          (ok bonus-amount)
        )
      )
      ERR_MILESTONE_NOT_FOUND
    )
  )
)

(define-read-only (get-milestone-info (employee principal) (milestone-id uint))
  (map-get? milestones { employee: employee, milestone-id: milestone-id })
)

(define-read-only (get-employee-milestone-status (employee principal) (milestone-id uint))
  (match (map-get? milestones { employee: employee, milestone-id: milestone-id })
    milestone-data
    (some {
      description: (get description milestone-data),
      bonus-amount: (get bonus-amount milestone-data),
      target-date: (get target-date milestone-data),
      achieved: (get achieved milestone-data),
      claimed: (get claimed milestone-data),
      achievement-date: (get achievement-date milestone-data),
      is-overdue: (> stacks-block-height (get target-date milestone-data))
    })
    none
  )
)

(define-public (set-leave-balance (employee principal) (leave-type uint) (total-days uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= leave-type u3) ERR_INVALID_LEAVE_TYPE)
    (asserts! (is-some (map-get? employees { employee: employee })) ERR_EMPLOYEE_NOT_FOUND)
    (map-set leave-balances
      { employee: employee, leave-type: leave-type }
      {
        total-days: total-days,
        used-days: u0,
        available-days: total-days
      }
    )
    (ok true)
  )
)

(define-public (request-leave (request-id uint) (leave-type uint) (start-date uint) (end-date uint) (days-requested uint) (reason (string-ascii 200)) (is-paid bool))
  (begin
    (asserts! (<= leave-type u3) ERR_INVALID_LEAVE_TYPE)
    (asserts! (< start-date end-date) ERR_INVALID_DATE_RANGE)
    (asserts! (> days-requested u0) ERR_INVALID_AMOUNT)
    (asserts! (is-some (map-get? employees { employee: tx-sender })) ERR_EMPLOYEE_NOT_FOUND)
    (asserts! (is-none (map-get? leave-requests { employee: tx-sender, request-id: request-id })) ERR_LEAVE_REQUEST_NOT_FOUND)
    (let
      (
        (current-balance (default-to { total-days: u0, used-days: u0, available-days: u0 }
          (map-get? leave-balances { employee: tx-sender, leave-type: leave-type })))
        (available-days (get available-days current-balance))
      )
      (asserts! (>= available-days days-requested) ERR_INSUFFICIENT_LEAVE_BALANCE)
      (map-set leave-requests
        { employee: tx-sender, request-id: request-id }
        {
          leave-type: leave-type,
          start-date: start-date,
          end-date: end-date,
          days-requested: days-requested,
          reason: reason,
          status: u0,
          requested-at: stacks-block-height,
          processed-at: u0,
          is-paid: is-paid
        }
      )
      (ok true)
    )
  )
)

(define-public (approve-leave-request (employee principal) (request-id uint) (approved bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? leave-requests { employee: employee, request-id: request-id })
      request-data
      (begin
        (asserts! (is-eq (get status request-data) u0) ERR_LEAVE_ALREADY_PROCESSED)
        (let
          (
            (leave-type (get leave-type request-data))
            (days-requested (get days-requested request-data))
            (new-status (if approved u1 u2))
            (current-balance (default-to { total-days: u0, used-days: u0, available-days: u0 }
              (map-get? leave-balances { employee: employee, leave-type: leave-type })))
          )
          (map-set leave-requests
            { employee: employee, request-id: request-id }
            (merge request-data {
              status: new-status,
              processed-at: stacks-block-height
            })
          )
          (if approved
            (map-set leave-balances
              { employee: employee, leave-type: leave-type }
              (merge current-balance {
                used-days: (+ (get used-days current-balance) days-requested),
                available-days: (- (get available-days current-balance) days-requested)
              })
            )
            true
          )
          (ok approved)
        )
      )
      ERR_LEAVE_REQUEST_NOT_FOUND
    )
  )
)

(define-public (process-payroll-with-leave (employee principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? employees { employee: employee })
      employee-data
      (begin
        (asserts! (get active employee-data) ERR_EMPLOYEE_INACTIVE)
        (asserts! (is-payment-due employee) ERR_PAYMENT_NOT_DUE)
        (let
          (
            (base-salary (get salary employee-data))
            (current-balance (get-company-balance))
            (current-time stacks-block-height)
            (unpaid-leave-days u0)
            (daily-salary (/ base-salary u30))
            (adjusted-salary (- base-salary (* daily-salary unpaid-leave-days)))
          )
          (asserts! (>= current-balance adjusted-salary) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? adjusted-salary tx-sender employee)))
          (map-set employees
            { employee: employee }
            (merge employee-data
              {
                last-payment: current-time,
                total-paid: (+ (get total-paid employee-data) adjusted-salary)
              }
            )
          )
          (update-company-balance (- current-balance adjusted-salary))
          (ok adjusted-salary)
        )
      )
      ERR_EMPLOYEE_NOT_FOUND
    )
  )
)

(define-read-only (get-leave-balance (employee principal) (leave-type uint))
  (map-get? leave-balances { employee: employee, leave-type: leave-type })
)

(define-read-only (get-leave-request (employee principal) (request-id uint))
  (map-get? leave-requests { employee: employee, request-id: request-id })
)

(define-read-only (get-leave-request-status (employee principal) (request-id uint))
  (match (map-get? leave-requests { employee: employee, request-id: request-id })
    request-data
    (some {
      leave-type: (get leave-type request-data),
      start-date: (get start-date request-data),
      end-date: (get end-date request-data),
      days-requested: (get days-requested request-data),
      status: (get status request-data),
      is-paid: (get is-paid request-data),
      requested-at: (get requested-at request-data),
      processed-at: (get processed-at request-data)
    })
    none
  )
)

(define-public (create-expense-category (category-id uint) (name (string-ascii 50)) (monthly-limit uint) (requires-receipt bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> monthly-limit u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? expense-categories { category-id: category-id })) ERR_INVALID_EXPENSE_CATEGORY)
    (map-set expense-categories
      { category-id: category-id }
      {
        name: name,
        monthly-limit: monthly-limit,
        requires-receipt: requires-receipt,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (submit-expense-claim (claim-id uint) (category-id uint) (amount uint) (description (string-ascii 200)) (receipt-hash (buff 32)) (expense-date uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-some (map-get? employees { employee: tx-sender })) ERR_EMPLOYEE_NOT_FOUND)
    (asserts! (is-none (map-get? expense-claims { employee: tx-sender, claim-id: claim-id })) ERR_EXPENSE_NOT_FOUND)
    (match (map-get? expense-categories { category-id: category-id })
      category-data
      (begin
        (asserts! (get active category-data) ERR_INVALID_EXPENSE_CATEGORY)
        (let
          (
            (current-month (/ stacks-block-height u144))
            (monthly-limit (get monthly-limit category-data))
            (current-budget (default-to { spent-amount: u0, remaining-budget: monthly-limit }
              (map-get? employee-expense-budgets { employee: tx-sender, category-id: category-id, month: current-month })))
            (remaining-budget (get remaining-budget current-budget))
          )
          (asserts! (>= remaining-budget amount) ERR_EXPENSE_LIMIT_EXCEEDED)
          (map-set expense-claims
            { employee: tx-sender, claim-id: claim-id }
            {
              category-id: category-id,
              amount: amount,
              description: description,
              receipt-hash: receipt-hash,
              expense-date: expense-date,
              submitted-at: stacks-block-height,
              status: u0,
              processed-at: u0,
              approved-by: none,
              reimbursed: false
            }
          )
          (map-set employee-expense-budgets
            { employee: tx-sender, category-id: category-id, month: current-month }
            {
              spent-amount: (+ (get spent-amount current-budget) amount),
              remaining-budget: (- remaining-budget amount)
            }
          )
          (ok true)
        )
      )
      ERR_INVALID_EXPENSE_CATEGORY
    )
  )
)

(define-public (approve-expense-claim (employee principal) (claim-id uint) (approved bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? expense-claims { employee: employee, claim-id: claim-id })
      claim-data
      (begin
        (asserts! (is-eq (get status claim-data) u0) ERR_EXPENSE_ALREADY_PROCESSED)
        (let
          (
            (new-status (if approved u1 u2))
            (amount (get amount claim-data))
            (category-id (get category-id claim-data))
            (current-month (/ stacks-block-height u144))
          )
          (map-set expense-claims
            { employee: employee, claim-id: claim-id }
            (merge claim-data {
              status: new-status,
              processed-at: stacks-block-height,
              approved-by: (some tx-sender)
            })
          )
          (if (not approved)
            (let
              (
                (current-budget (default-to { spent-amount: u0, remaining-budget: u0 }
                  (map-get? employee-expense-budgets { employee: employee, category-id: category-id, month: current-month })))
              )
              (map-set employee-expense-budgets
                { employee: employee, category-id: category-id, month: current-month }
                {
                  spent-amount: (- (get spent-amount current-budget) amount),
                  remaining-budget: (+ (get remaining-budget current-budget) amount)
                }
              )
            )
            true
          )
          (ok approved)
        )
      )
      ERR_EXPENSE_NOT_FOUND
    )
  )
)

(define-public (process-expense-reimbursement (employee principal) (claim-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? expense-claims { employee: employee, claim-id: claim-id })
      claim-data
      (begin
        (asserts! (is-eq (get status claim-data) u1) ERR_EXPENSE_ALREADY_PROCESSED)
        (asserts! (not (get reimbursed claim-data)) ERR_EXPENSE_ALREADY_PROCESSED)
        (let
          (
            (amount (get amount claim-data))
            (current-balance (get-company-balance))
          )
          (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? amount tx-sender employee)))
          (map-set expense-claims
            { employee: employee, claim-id: claim-id }
            (merge claim-data { reimbursed: true })
          )
          (update-company-balance (- current-balance amount))
          (ok amount)
        )
      )
      ERR_EXPENSE_NOT_FOUND
    )
  )
)

(define-public (claim-expense-reimbursement (claim-id uint))
  (begin
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? expense-claims { employee: tx-sender, claim-id: claim-id })
      claim-data
      (begin
        (asserts! (is-eq (get status claim-data) u1) ERR_EXPENSE_ALREADY_PROCESSED)
        (asserts! (not (get reimbursed claim-data)) ERR_EXPENSE_ALREADY_PROCESSED)
        (let
          (
            (amount (get amount claim-data))
            (current-balance (get-company-balance))
          )
          (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
          (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
          (map-set expense-claims
            { employee: tx-sender, claim-id: claim-id }
            (merge claim-data { reimbursed: true })
          )
          (update-company-balance (- current-balance amount))
          (ok amount)
        )
      )
      ERR_EXPENSE_NOT_FOUND
    )
  )
)

(define-read-only (get-expense-category (category-id uint))
  (map-get? expense-categories { category-id: category-id })
)

(define-read-only (get-expense-claim (employee principal) (claim-id uint))
  (map-get? expense-claims { employee: employee, claim-id: claim-id })
)

(define-read-only (get-employee-expense-budget (employee principal) (category-id uint) (month uint))
  (map-get? employee-expense-budgets { employee: employee, category-id: category-id, month: month })
)

(define-read-only (get-expense-claim-status (employee principal) (claim-id uint))
  (match (map-get? expense-claims { employee: employee, claim-id: claim-id })
    claim-data
    (some {
      category-id: (get category-id claim-data),
      amount: (get amount claim-data),
      description: (get description claim-data),
      expense-date: (get expense-date claim-data),
      status: (get status claim-data),
      submitted-at: (get submitted-at claim-data),
      processed-at: (get processed-at claim-data),
      reimbursed: (get reimbursed claim-data),
      approved-by: (get approved-by claim-data)
    })
    none
  )
)

(define-public (set-overtime-config (employee principal) (hourly-rate uint) (default-multiplier uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> hourly-rate u0) ERR_INVALID_AMOUNT)
    (asserts! (>= default-multiplier u100) ERR_INVALID_MULTIPLIER)
    (asserts! (is-some (map-get? employees { employee: employee })) ERR_EMPLOYEE_NOT_FOUND)
    (map-set employee-overtime-config
      { employee: employee }
      {
        hourly-rate: hourly-rate,
        default-multiplier: default-multiplier,
        total-overtime-hours: u0,
        total-overtime-paid: u0
      }
    )
    (ok true)
  )
)

(define-public (submit-overtime (overtime-id uint) (hours-worked uint) (multiplier uint) (work-date uint) (description (string-ascii 200)))
  (begin
    (asserts! (> hours-worked u0) ERR_INVALID_OVERTIME_HOURS)
    (asserts! (>= multiplier u100) ERR_INVALID_MULTIPLIER)
    (asserts! (is-some (map-get? employees { employee: tx-sender })) ERR_EMPLOYEE_NOT_FOUND)
    (asserts! (is-none (map-get? overtime-records { employee: tx-sender, overtime-id: overtime-id })) ERR_OVERTIME_NOT_FOUND)
    (asserts! (is-some (map-get? employee-overtime-config { employee: tx-sender })) ERR_OVERTIME_NOT_FOUND)
    (map-set overtime-records
      { employee: tx-sender, overtime-id: overtime-id }
      {
        hours-worked: hours-worked,
        multiplier: multiplier,
        work-date: work-date,
        description: description,
        submitted-at: stacks-block-height,
        approved: false,
        paid: false,
        amount-paid: u0
      }
    )
    (ok true)
  )
)

(define-public (approve-overtime (employee principal) (overtime-id uint) (approved bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? overtime-records { employee: employee, overtime-id: overtime-id })
      overtime-data
      (begin
        (asserts! (not (get approved overtime-data)) ERR_OVERTIME_ALREADY_PAID)
        (map-set overtime-records
          { employee: employee, overtime-id: overtime-id }
          (merge overtime-data { approved: approved })
        )
        (ok approved)
      )
      ERR_OVERTIME_NOT_FOUND
    )
  )
)

(define-public (process-overtime-payment (employee principal) (overtime-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? overtime-records { employee: employee, overtime-id: overtime-id })
      overtime-data
      (begin
        (asserts! (get approved overtime-data) ERR_UNAUTHORIZED)
        (asserts! (not (get paid overtime-data)) ERR_OVERTIME_ALREADY_PAID)
        (match (map-get? employee-overtime-config { employee: employee })
          config-data
          (let
            (
              (hours-worked (get hours-worked overtime-data))
              (multiplier (get multiplier overtime-data))
              (hourly-rate (get hourly-rate config-data))
              (overtime-amount (/ (* (* hourly-rate hours-worked) multiplier) u100))
              (current-balance (get-company-balance))
            )
            (asserts! (>= current-balance overtime-amount) ERR_INSUFFICIENT_FUNDS)
            (try! (as-contract (stx-transfer? overtime-amount tx-sender employee)))
            (map-set overtime-records
              { employee: employee, overtime-id: overtime-id }
              (merge overtime-data {
                paid: true,
                amount-paid: overtime-amount
              })
            )
            (map-set employee-overtime-config
              { employee: employee }
              (merge config-data {
                total-overtime-hours: (+ (get total-overtime-hours config-data) hours-worked),
                total-overtime-paid: (+ (get total-overtime-paid config-data) overtime-amount)
              })
            )
            (update-company-balance (- current-balance overtime-amount))
            (ok overtime-amount)
          )
          ERR_OVERTIME_NOT_FOUND
        )
      )
      ERR_OVERTIME_NOT_FOUND
    )
  )
)

(define-public (claim-overtime-payment (overtime-id uint))
  (begin
    (asserts! (not (var-get paused)) ERR_PAUSED)
    (match (map-get? overtime-records { employee: tx-sender, overtime-id: overtime-id })
      overtime-data
      (begin
        (asserts! (get approved overtime-data) ERR_UNAUTHORIZED)
        (asserts! (not (get paid overtime-data)) ERR_OVERTIME_ALREADY_PAID)
        (match (map-get? employee-overtime-config { employee: tx-sender })
          config-data
          (let
            (
              (hours-worked (get hours-worked overtime-data))
              (multiplier (get multiplier overtime-data))
              (hourly-rate (get hourly-rate config-data))
              (overtime-amount (/ (* (* hourly-rate hours-worked) multiplier) u100))
              (current-balance (get-company-balance))
            )
            (asserts! (>= current-balance overtime-amount) ERR_INSUFFICIENT_FUNDS)
            (try! (as-contract (stx-transfer? overtime-amount tx-sender tx-sender)))
            (map-set overtime-records
              { employee: tx-sender, overtime-id: overtime-id }
              (merge overtime-data {
                paid: true,
                amount-paid: overtime-amount
              })
            )
            (map-set employee-overtime-config
              { employee: tx-sender }
              (merge config-data {
                total-overtime-hours: (+ (get total-overtime-hours config-data) hours-worked),
                total-overtime-paid: (+ (get total-overtime-paid config-data) overtime-amount)
              })
            )
            (update-company-balance (- current-balance overtime-amount))
            (ok overtime-amount)
          )
          ERR_OVERTIME_NOT_FOUND
        )
      )
      ERR_OVERTIME_NOT_FOUND
    )
  )
)

(define-read-only (get-overtime-config (employee principal))
  (map-get? employee-overtime-config { employee: employee })
)

(define-read-only (get-overtime-record (employee principal) (overtime-id uint))
  (map-get? overtime-records { employee: employee, overtime-id: overtime-id })
)

(define-read-only (calculate-overtime-amount (employee principal) (hours uint) (multiplier uint))
  (match (map-get? employee-overtime-config { employee: employee })
    config-data
    (some (/ (* (* (get hourly-rate config-data) hours) multiplier) u100))
    none
  )
)

(define-read-only (get-overtime-status (employee principal) (overtime-id uint))
  (match (map-get? overtime-records { employee: employee, overtime-id: overtime-id })
    overtime-data
    (some {
      hours-worked: (get hours-worked overtime-data),
      multiplier: (get multiplier overtime-data),
      work-date: (get work-date overtime-data),
      submitted-at: (get submitted-at overtime-data),
      approved: (get approved overtime-data),
      paid: (get paid overtime-data),
      amount-paid: (get amount-paid overtime-data)
    })
    none
  )
)

(define-public (set-paused (status bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set paused status)
    (ok status)
  )
)

(define-read-only (get-paused)
  (var-get paused)
)
