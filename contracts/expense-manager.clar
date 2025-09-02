;; Corporate Expense Management Smart Contract
;; A business spending platform with real-time expense approval, receipt verification, 
;; automated accounting integration, and policy compliance checking.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_EXPENSE_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_PROCESSED (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_POLICY_VIOLATION (err u104))
(define-constant ERR_INSUFFICIENT_BUDGET (err u105))
(define-constant ERR_INVALID_RECEIPT (err u106))
(define-constant ERR_EMPLOYEE_NOT_FOUND (err u107))

;; Expense Status
(define-constant STATUS_PENDING u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_REJECTED u2)
(define-constant STATUS_REIMBURSED u3)

;; Expense Categories
(define-constant CATEGORY_TRAVEL u0)
(define-constant CATEGORY_MEALS u1)
(define-constant CATEGORY_OFFICE u2)
(define-constant CATEGORY_TRAINING u3)
(define-constant CATEGORY_OTHER u4)

;; Data Maps
(define-map employees 
  { employee-id: principal }
  {
    name: (string-ascii 100),
    department: (string-ascii 50),
    manager: principal,
    spending-limit: uint,
    active: bool
  }
)

(define-map expenses
  { expense-id: uint }
  {
    employee: principal,
    amount: uint,
    category: uint,
    description: (string-ascii 200),
    receipt-hash: (string-ascii 64),
    submission-time: uint,
    status: uint,
    approver: (optional principal),
    approval-time: (optional uint),
    policy-compliant: bool
  }
)

(define-map department-budgets
  { department: (string-ascii 50) }
  {
    total-budget: uint,
    used-budget: uint,
    fiscal-year: uint
  }
)

(define-map expense-policies
  { category: uint }
  {
    max-amount: uint,
    requires-receipt: bool,
    auto-approve-limit: uint
  }
)

(define-map approval-workflows
  { employee: principal }
  {
    primary-approver: principal,
    secondary-approver: (optional principal),
    escalation-limit: uint
  }
)

;; Data Variables
(define-data-var expense-counter uint u0)
(define-data-var contract-active bool true)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT_OWNER)
      (is-employee caller)
      (is-manager caller))
)

(define-private (is-employee (user principal))
  (is-some (map-get? employees { employee-id: user }))
)

(define-private (is-manager (user principal))
  (is-some (map-get? employees { employee-id: user }))
)

(define-private (validate-expense-policy (category uint) (amount uint) (has-receipt bool))
  (let ((policy (map-get? expense-policies { category: category })))
    (match policy
      policy-data 
        (and 
          (<= amount (get max-amount policy-data))
          (or (not (get requires-receipt policy-data)) has-receipt)
        )
      true ;; No policy means allowed
    )
  )
)

(define-private (check-budget-availability (department (string-ascii 50)) (amount uint))
  (let ((budget (map-get? department-budgets { department: department })))
    (match budget
      budget-data
        (<= (+ (get used-budget budget-data) amount) (get total-budget budget-data))
      true ;; No budget limit means allowed
    )
  )
)

(define-private (auto-approve-eligible (amount uint) (category uint))
  (let ((policy (map-get? expense-policies { category: category })))
    (match policy
      policy-data (<= amount (get auto-approve-limit policy-data))
      false
    )
  )
)

;; Public Functions

;; Employee Management
(define-public (register-employee 
    (employee principal) 
    (name (string-ascii 100)) 
    (department (string-ascii 50))
    (manager principal)
    (spending-limit uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set employees 
      { employee-id: employee }
      {
        name: name,
        department: department,
        manager: manager,
        spending-limit: spending-limit,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (deactivate-employee (employee principal))
  (let ((employee-data (unwrap! (map-get? employees { employee-id: employee }) ERR_EMPLOYEE_NOT_FOUND)))
    (begin
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
      (map-set employees
        { employee-id: employee }
        (merge employee-data { active: false })
      )
      (ok true)
    )
  )
)

;; Expense Submission
(define-public (submit-expense 
    (amount uint)
    (category uint) 
    (description (string-ascii 200))
    (receipt-hash (string-ascii 64)))
  (let 
    (
      (expense-id (+ (var-get expense-counter) u1))
      (employee-data (unwrap! (map-get? employees { employee-id: tx-sender }) ERR_EMPLOYEE_NOT_FOUND))
      (has-receipt (> (len receipt-hash) u0))
      (is-policy-compliant (validate-expense-policy category amount has-receipt))
      (can-auto-approve (and is-policy-compliant (auto-approve-eligible amount category)))
    )
    (begin
      (asserts! (var-get contract-active) ERR_NOT_AUTHORIZED)
      (asserts! (get active employee-data) ERR_NOT_AUTHORIZED)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (<= amount (get spending-limit employee-data)) ERR_POLICY_VIOLATION)
      (asserts! (check-budget-availability (get department employee-data) amount) ERR_INSUFFICIENT_BUDGET)
      
      ;; Create expense record
      (map-set expenses
        { expense-id: expense-id }
        {
          employee: tx-sender,
          amount: amount,
          category: category,
          description: description,
          receipt-hash: receipt-hash,
          submission-time: stacks-block-height,
          status: (if can-auto-approve STATUS_APPROVED STATUS_PENDING),
          approver: (if can-auto-approve (some CONTRACT_OWNER) none),
          approval-time: (if can-auto-approve (some stacks-block-height) none),
          policy-compliant: is-policy-compliant
        }
      )
      
      ;; Update budget if auto-approved
      (if can-auto-approve
        (unwrap-panic (update-department-budget (get department employee-data) amount))
        true
      )
      
      (var-set expense-counter expense-id)
      (ok expense-id)
    )
  )
)

;; Expense Approval
(define-public (approve-expense (expense-id uint))
  (let 
    (
      (expense (unwrap! (map-get? expenses { expense-id: expense-id }) ERR_EXPENSE_NOT_FOUND))
      (employee-data (unwrap! (map-get? employees { employee-id: (get employee expense) }) ERR_EMPLOYEE_NOT_FOUND))
    )
    (begin
      (asserts! (is-eq (get status expense) STATUS_PENDING) ERR_ALREADY_PROCESSED)
      (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                    (is-eq tx-sender (get manager employee-data))) ERR_NOT_AUTHORIZED)
      (asserts! (check-budget-availability (get department employee-data) (get amount expense)) ERR_INSUFFICIENT_BUDGET)
      
      ;; Update expense status
      (map-set expenses
        { expense-id: expense-id }
        (merge expense {
          status: STATUS_APPROVED,
          approver: (some tx-sender),
          approval-time: (some stacks-block-height)
        })
      )
      
      ;; Update department budget
      (unwrap-panic (update-department-budget (get department employee-data) (get amount expense)))
      (ok true)
    )
  )
)

(define-public (reject-expense (expense-id uint))
  (let 
    (
      (expense (unwrap! (map-get? expenses { expense-id: expense-id }) ERR_EXPENSE_NOT_FOUND))
      (employee-data (unwrap! (map-get? employees { employee-id: (get employee expense) }) ERR_EMPLOYEE_NOT_FOUND))
    )
    (begin
      (asserts! (is-eq (get status expense) STATUS_PENDING) ERR_ALREADY_PROCESSED)
      (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                    (is-eq tx-sender (get manager employee-data))) ERR_NOT_AUTHORIZED)
      
      (map-set expenses
        { expense-id: expense-id }
        (merge expense {
          status: STATUS_REJECTED,
          approver: (some tx-sender),
          approval-time: (some stacks-block-height)
        })
      )
      (ok true)
    )
  )
)

;; Budget Management
(define-public (set-department-budget 
    (department (string-ascii 50))
    (budget uint)
    (fiscal-year uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set department-budgets
      { department: department }
      {
        total-budget: budget,
        used-budget: u0,
        fiscal-year: fiscal-year
      }
    )
    (ok true)
  )
)

(define-private (update-department-budget (department (string-ascii 50)) (amount uint))
  (let ((budget (map-get? department-budgets { department: department })))
    (match budget
      budget-data
        (begin
          (map-set department-budgets
            { department: department }
            (merge budget-data { used-budget: (+ (get used-budget budget-data) amount) })
          )
          (ok true)
        )
      (ok true) ;; No budget tracking for this department
    )
  )
)

;; Policy Management
(define-public (set-expense-policy
    (category uint)
    (max-amount uint)
    (requires-receipt bool)
    (auto-approve-limit uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set expense-policies
      { category: category }
      {
        max-amount: max-amount,
        requires-receipt: requires-receipt,
        auto-approve-limit: auto-approve-limit
      }
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-expense (expense-id uint))
  (map-get? expenses { expense-id: expense-id })
)

(define-read-only (get-employee (employee-id principal))
  (map-get? employees { employee-id: employee-id })
)

(define-read-only (get-department-budget (department (string-ascii 50)))
  (map-get? department-budgets { department: department })
)

(define-read-only (get-expense-policy (category uint))
  (map-get? expense-policies { category: category })
)

(define-read-only (get-expense-count)
  (var-get expense-counter)
)

(define-read-only (is-contract-active)
  (var-get contract-active)
)

;; Administrative Functions
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)

