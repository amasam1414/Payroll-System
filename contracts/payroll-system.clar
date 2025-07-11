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

(define-data-var total-employees uint u0)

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

(define-public (withdraw-funds (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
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