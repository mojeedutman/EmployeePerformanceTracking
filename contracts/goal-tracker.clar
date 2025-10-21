;; EmployeePerformanceTracking - Goal Tracker Contract
;; Employee performance tracking system with objective metrics, goal tracking, and transparent promotion criteria

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u2000))
(define-constant ERR_EMPLOYEE_NOT_FOUND (err u2001))
(define-constant ERR_DEPARTMENT_NOT_FOUND (err u2002))
(define-constant ERR_GOAL_NOT_FOUND (err u2003))
(define-constant ERR_INVALID_GOAL_TYPE (err u2004))
(define-constant ERR_INVALID_STATUS (err u2005))
(define-constant ERR_ACCESS_DENIED (err u2006))
(define-constant ERR_ALREADY_EXISTS (err u2007))
(define-constant ERR_INVALID_SCORE (err u2008))
(define-constant ERR_GOAL_EXPIRED (err u2009))
(define-constant ERR_INVALID_PERMISSION (err u2010))
(define-constant ERR_MILESTONE_NOT_FOUND (err u2011))

;; Goal types
(define-constant GOAL_INDIVIDUAL u1)
(define-constant GOAL_TEAM u2)
(define-constant GOAL_DEPARTMENTAL u3)
(define-constant GOAL_ORGANIZATIONAL u4)

;; Goal status
(define-constant STATUS_DRAFT u1)
(define-constant STATUS_ACTIVE u2)
(define-constant STATUS_IN_PROGRESS u3)
(define-constant STATUS_COMPLETED u4)
(define-constant STATUS_OVERDUE u5)
(define-constant STATUS_CANCELLED u6)

;; Performance ratings
(define-constant RATING_EXCEEDS u5)
(define-constant RATING_MEETS u4)
(define-constant RATING_PARTIAL u3)
(define-constant RATING_BELOW u2)
(define-constant RATING_UNSATISFACTORY u1)

;; Employee levels
(define-constant LEVEL_JUNIOR u1)
(define-constant LEVEL_MID u2)
(define-constant LEVEL_SENIOR u3)
(define-constant LEVEL_LEAD u4)
(define-constant LEVEL_MANAGER u5)
(define-constant LEVEL_DIRECTOR u6)

;; Permission levels
(define-constant PERM_EMPLOYEE u1)
(define-constant PERM_SUPERVISOR u2)
(define-constant PERM_MANAGER u3)
(define-constant PERM_HR u4)
(define-constant PERM_ADMIN u5)

;; Data Maps and Variables

;; Employee profiles
(define-map employee-profiles
  { employee-id: principal }
  {
    name: (string-ascii 100),
    department-id: uint,
    position: (string-ascii 100),
    level: uint,
    supervisor: (optional principal),
    hire-date: uint,
    total-goals: uint,
    completed-goals: uint,
    current-rating: uint,
    performance-score: uint,
    last-review: uint,
    next-review: uint,
    promotion-eligible: bool,
    active: bool
  }
)

;; Department structure
(define-map departments
  { department-id: uint }
  {
    name: (string-ascii 100),
    manager: principal,
    budget: uint,
    headcount: uint,
    performance-target: uint,
    current-performance: uint,
    created-date: uint,
    active: bool
  }
)

;; Goal definitions
(define-map employee-goals
  { goal-id: uint }
  {
    title: (string-ascii 200),
    description: (string-ascii 500),
    employee: principal,
    department-id: uint,
    goal-type: uint,
    priority: uint,
    target-value: uint,
    current-value: uint,
    measurement-unit: (string-ascii 50),
    start-date: uint,
    target-date: uint,
    status: uint,
    weight: uint,
    created-by: principal,
    approved-by: (optional principal),
    completion-date: (optional uint),
    final-score: (optional uint),
    comments: (string-ascii 300)
  }
)

;; Goal milestones
(define-map goal-milestones
  { milestone-id: uint }
  {
    goal-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    target-date: uint,
    completion-date: (optional uint),
    status: uint,
    completion-percentage: uint,
    evidence: (string-ascii 200),
    verified-by: (optional principal),
    verification-date: (optional uint)
  }
)

;; Performance reviews
(define-map performance-reviews
  { review-id: uint }
  {
    employee: principal,
    reviewer: principal,
    review-period-start: uint,
    review-period-end: uint,
    overall-rating: uint,
    goal-achievement-score: uint,
    behavioral-score: uint,
    skill-assessment-score: uint,
    strengths: (string-ascii 500),
    areas-for-improvement: (string-ascii 500),
    development-plan: (string-ascii 500),
    promotion-recommendation: bool,
    salary-adjustment: uint,
    review-date: uint,
    employee-acknowledgment: bool,
    hr-approved: bool
  }
)

;; Promotion criteria
(define-map promotion-criteria
  { criteria-id: uint }
  {
    from-level: uint,
    to-level: uint,
    department-id: uint,
    min-performance-score: uint,
    min-goals-completed: uint,
    min-tenure: uint,
    required-skills: (list 10 (string-ascii 50)),
    approval-levels: uint,
    active: bool
  }
)

;; Global counters
(define-data-var next-department-id uint u1)
(define-data-var next-goal-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var next-criteria-id uint u1)
(define-data-var total-employees uint u0)
(define-data-var total-goals uint u0)
(define-data-var total-completed-goals uint u0)

;; Private Functions

;; Check if user has required permission level
(define-private (has-permission (user principal) (required-level uint))
  (let ((employee-data (map-get? employee-profiles { employee-id: user })))
    (match employee-data
      employee-info
        (or (is-eq user CONTRACT_OWNER)
            (>= (get-permission-level user) required-level))
      false
    )
  )
)

;; Get user's permission level based on role
(define-private (get-permission-level (user principal))
  (let ((employee-data (unwrap! (map-get? employee-profiles { employee-id: user }) u0)))
    (let ((level (get level employee-data)))
      (if (>= level LEVEL_DIRECTOR)
          PERM_ADMIN
          (if (>= level LEVEL_MANAGER)
              PERM_MANAGER
              (if (>= level LEVEL_LEAD)
                  PERM_SUPERVISOR
                  PERM_EMPLOYEE
              )
          )
      )
    )
  )
)

;; Calculate goal completion percentage
(define-private (calculate-goal-completion (current-value uint) (target-value uint))
  (if (> target-value u0)
      (let ((percentage (/ (* current-value u100) target-value)))
        (if (> percentage u100) u100 percentage))
      u0
  )
)

;; Validate SMART goal criteria
(define-private (validate-smart-goal (title (string-ascii 200)) (target-value uint) (target-date uint))
  (and (> (len title) u10)
       (> target-value u0)
       (> target-date stacks-block-height)
       (< target-date (+ stacks-block-height u52560))) ;; Within 1 year
)

;; Calculate performance score based on goal achievements
(define-private (calculate-performance-score (employee principal))
  (let ((employee-data (unwrap! (map-get? employee-profiles { employee-id: employee }) u0)))
    (let ((employee-total-goals (get total-goals employee-data))
          (employee-completed-goals (get completed-goals employee-data)))
      (if (> employee-total-goals u0)
          (/ (* employee-completed-goals u100) employee-total-goals)
          u50  ;; Default score for new employees
      )
    )
  )
)

;; Check promotion eligibility
(define-private (check-promotion-eligibility (employee principal) (target-level uint))
  (let ((employee-data (unwrap! (map-get? employee-profiles { employee-id: employee }) false))
        (current-level (get level employee-data))
        (performance-score (get performance-score employee-data)))
    ;; Simplified eligibility check
    (and (< current-level target-level)
         (> performance-score u75)
         (> (get completed-goals employee-data) u5))
  )
)

;; Update employee performance metrics
(define-private (update-employee-metrics (employee principal))
  (let ((current-data (unwrap! (map-get? employee-profiles { employee-id: employee }) false))
        (new-score (calculate-performance-score employee)))
    (map-set employee-profiles { employee-id: employee }
      {
        name: (get name current-data),
        department-id: (get department-id current-data),
        position: (get position current-data),
        level: (get level current-data),
        supervisor: (get supervisor current-data),
        hire-date: (get hire-date current-data),
        total-goals: (get total-goals current-data),
        completed-goals: (get completed-goals current-data),
        current-rating: (get current-rating current-data),
        performance-score: new-score,
        last-review: (get last-review current-data),
        next-review: (get next-review current-data),
        promotion-eligible: (check-promotion-eligibility employee (+ (get level current-data) u1)),
        active: (get active current-data)
      }
    )
    true
  )
)

;; Public Functions

;; Register employee profile
(define-public (register-employee (employee principal) (name (string-ascii 100)) (department-id uint) (position (string-ascii 100)) (level uint) (supervisor (optional principal)))
  (begin
    (asserts! (has-permission tx-sender PERM_HR) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? employee-profiles { employee-id: employee })) ERR_ALREADY_EXISTS)
    (asserts! (is-some (map-get? departments { department-id: department-id })) ERR_DEPARTMENT_NOT_FOUND)
    (asserts! (<= level LEVEL_DIRECTOR) ERR_INVALID_STATUS)
    
    (map-set employee-profiles { employee-id: employee }
      {
        name: name,
        department-id: department-id,
        position: position,
        level: level,
        supervisor: supervisor,
        hire-date: stacks-block-height,
        total-goals: u0,
        completed-goals: u0,
        current-rating: RATING_MEETS,
        performance-score: u50,
        last-review: stacks-block-height,
        next-review: (+ stacks-block-height u26280), ;; 6 months
        promotion-eligible: false,
        active: true
      }
    )
    
    (var-set total-employees (+ (var-get total-employees) u1))
    (ok true)
  )
)

;; Create department
(define-public (create-department (name (string-ascii 100)) (manager principal) (budget uint) (performance-target uint))
  (let ((department-id (var-get next-department-id)))
    (asserts! (has-permission tx-sender PERM_ADMIN) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u3) ERR_DEPARTMENT_NOT_FOUND)
    
    (map-set departments { department-id: department-id }
      {
        name: name,
        manager: manager,
        budget: budget,
        headcount: u0,
        performance-target: performance-target,
        current-performance: u0,
        created-date: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-department-id (+ department-id u1))
    (ok department-id)
  )
)

;; Create employee goal
(define-public (create-goal (employee principal) (title (string-ascii 200)) (description (string-ascii 500)) (goal-type uint) (target-value uint) (target-date uint) (weight uint) (measurement-unit (string-ascii 50)))
  (let ((goal-id (var-get next-goal-id))
        (employee-data (unwrap! (map-get? employee-profiles { employee-id: employee }) ERR_EMPLOYEE_NOT_FOUND)))
    
    (asserts! (or (is-eq tx-sender employee)
                  (has-permission tx-sender PERM_SUPERVISOR)
                  (match (get supervisor employee-data)
                    supervisor-principal (is-eq tx-sender supervisor-principal)
                    true))
              ERR_UNAUTHORIZED)
    (asserts! (<= goal-type GOAL_ORGANIZATIONAL) ERR_INVALID_GOAL_TYPE)
    (asserts! (validate-smart-goal title target-value target-date) ERR_INVALID_STATUS)
    (asserts! (<= weight u100) ERR_INVALID_SCORE)
    
    (map-set employee-goals { goal-id: goal-id }
      {
        title: title,
        description: description,
        employee: employee,
        department-id: (get department-id employee-data),
        goal-type: goal-type,
        priority: u3, ;; Default medium priority
        target-value: target-value,
        current-value: u0,
        measurement-unit: measurement-unit,
        start-date: stacks-block-height,
        target-date: target-date,
        status: STATUS_ACTIVE,
        weight: weight,
        created-by: tx-sender,
        approved-by: none,
        completion-date: none,
        final-score: none,
        comments: ""
      }
    )
    
    ;; Update employee goal count
    (map-set employee-profiles { employee-id: employee }
      {
        name: (get name employee-data),
        department-id: (get department-id employee-data),
        position: (get position employee-data),
        level: (get level employee-data),
        supervisor: (get supervisor employee-data),
        hire-date: (get hire-date employee-data),
        total-goals: (+ (get total-goals employee-data) u1),
        completed-goals: (get completed-goals employee-data),
        current-rating: (get current-rating employee-data),
        performance-score: (get performance-score employee-data),
        last-review: (get last-review employee-data),
        next-review: (get next-review employee-data),
        promotion-eligible: (get promotion-eligible employee-data),
        active: (get active employee-data)
      }
    )
    
    (var-set next-goal-id (+ goal-id u1))
    (var-set total-goals (+ (var-get total-goals) u1))
    
    (ok goal-id)
  )
)

;; Update goal progress
(define-public (update-goal-progress (goal-id uint) (current-value uint) (comments (string-ascii 300)))
  (let ((goal-data (unwrap! (map-get? employee-goals { goal-id: goal-id }) ERR_GOAL_NOT_FOUND))
        (completion-percentage (calculate-goal-completion current-value (get target-value goal-data))))
    
    (asserts! (or (is-eq tx-sender (get employee goal-data))
                  (has-permission tx-sender PERM_SUPERVISOR))
              ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status goal-data) STATUS_ACTIVE) ERR_INVALID_STATUS)
    
    (let ((new-status (if (>= completion-percentage u100)
                          STATUS_COMPLETED
                          (if (> stacks-block-height (get target-date goal-data))
                              STATUS_OVERDUE
                              STATUS_IN_PROGRESS))))
      
      (map-set employee-goals { goal-id: goal-id }
        {
          title: (get title goal-data),
          description: (get description goal-data),
          employee: (get employee goal-data),
          department-id: (get department-id goal-data),
          goal-type: (get goal-type goal-data),
          priority: (get priority goal-data),
          target-value: (get target-value goal-data),
          current-value: current-value,
          measurement-unit: (get measurement-unit goal-data),
          start-date: (get start-date goal-data),
          target-date: (get target-date goal-data),
          status: new-status,
          weight: (get weight goal-data),
          created-by: (get created-by goal-data),
          approved-by: (get approved-by goal-data),
          completion-date: (if (is-eq new-status STATUS_COMPLETED)
                              (some stacks-block-height)
                              (get completion-date goal-data)),
          final-score: (if (is-eq new-status STATUS_COMPLETED)
                          (some completion-percentage)
                          (get final-score goal-data)),
          comments: comments
        }
      )
      
      ;; Update employee metrics if goal completed
      (if (is-eq new-status STATUS_COMPLETED)
          (begin
            (match (map-get? employee-profiles { employee-id: (get employee goal-data) })
              employee-data
                (begin
                  (map-set employee-profiles { employee-id: (get employee goal-data) }
                    {
                      name: (get name employee-data),
                      department-id: (get department-id employee-data),
                      position: (get position employee-data),
                      level: (get level employee-data),
                      supervisor: (get supervisor employee-data),
                      hire-date: (get hire-date employee-data),
                      total-goals: (get total-goals employee-data),
                      completed-goals: (+ (get completed-goals employee-data) u1),
                      current-rating: (get current-rating employee-data),
                      performance-score: (get performance-score employee-data),
                      last-review: (get last-review employee-data),
                      next-review: (get next-review employee-data),
                      promotion-eligible: (get promotion-eligible employee-data),
                      active: (get active employee-data)
                    }
                  )
                  (var-set total-completed-goals (+ (var-get total-completed-goals) u1))
                  (update-employee-metrics (get employee goal-data))
                )
              false
            )
          )
          true
      )
      
      (ok {
        goal-id: goal-id,
        completion-percentage: completion-percentage,
        status: new-status,
        updated-date: stacks-block-height
      })
    )
  )
)

;; Create goal milestone
(define-public (create-milestone (goal-id uint) (title (string-ascii 100)) (description (string-ascii 300)) (target-date uint))
  (let ((milestone-id (var-get next-milestone-id))
        (goal-data (unwrap! (map-get? employee-goals { goal-id: goal-id }) ERR_GOAL_NOT_FOUND)))
    
    (asserts! (or (is-eq tx-sender (get employee goal-data))
                  (has-permission tx-sender PERM_SUPERVISOR))
              ERR_UNAUTHORIZED)
    (asserts! (> (len title) u5) ERR_MILESTONE_NOT_FOUND)
    (asserts! (> target-date stacks-block-height) ERR_INVALID_STATUS)
    
    (map-set goal-milestones { milestone-id: milestone-id }
      {
        goal-id: goal-id,
        title: title,
        description: description,
        target-date: target-date,
        completion-date: none,
        status: STATUS_ACTIVE,
        completion-percentage: u0,
        evidence: "",
        verified-by: none,
        verification-date: none
      }
    )
    
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

;; Complete milestone
(define-public (complete-milestone (milestone-id uint) (evidence (string-ascii 200)))
  (let ((milestone-data (unwrap! (map-get? goal-milestones { milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
        (goal-data (unwrap! (map-get? employee-goals { goal-id: (get goal-id milestone-data) }) ERR_GOAL_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender (get employee goal-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone-data) STATUS_ACTIVE) ERR_INVALID_STATUS)
    
    (map-set goal-milestones { milestone-id: milestone-id }
      {
        goal-id: (get goal-id milestone-data),
        title: (get title milestone-data),
        description: (get description milestone-data),
        target-date: (get target-date milestone-data),
        completion-date: (some stacks-block-height),
        status: STATUS_COMPLETED,
        completion-percentage: u100,
        evidence: evidence,
        verified-by: none,
        verification-date: none
      }
    )
    
    (ok true)
  )
)

;; Conduct performance review
(define-public (conduct-review (employee principal) (overall-rating uint) (goal-achievement-score uint) (behavioral-score uint) (strengths (string-ascii 500)) (areas-for-improvement (string-ascii 500)) (promotion-recommendation bool))
  (let ((review-id (var-get next-review-id))
        (employee-data (unwrap! (map-get? employee-profiles { employee-id: employee }) ERR_EMPLOYEE_NOT_FOUND)))
    
    (asserts! (has-permission tx-sender PERM_SUPERVISOR) ERR_UNAUTHORIZED)
    (asserts! (<= overall-rating RATING_EXCEEDS) ERR_INVALID_SCORE)
    (asserts! (<= goal-achievement-score u100) ERR_INVALID_SCORE)
    (asserts! (<= behavioral-score u100) ERR_INVALID_SCORE)
    
    (map-set performance-reviews { review-id: review-id }
      {
        employee: employee,
        reviewer: tx-sender,
        review-period-start: (get last-review employee-data),
        review-period-end: stacks-block-height,
        overall-rating: overall-rating,
        goal-achievement-score: goal-achievement-score,
        behavioral-score: behavioral-score,
        skill-assessment-score: u0,
        strengths: strengths,
        areas-for-improvement: areas-for-improvement,
        development-plan: "",
        promotion-recommendation: promotion-recommendation,
        salary-adjustment: u0,
        review-date: stacks-block-height,
        employee-acknowledgment: false,
        hr-approved: false
      }
    )
    
    ;; Update employee profile with review data
    (map-set employee-profiles { employee-id: employee }
      {
        name: (get name employee-data),
        department-id: (get department-id employee-data),
        position: (get position employee-data),
        level: (get level employee-data),
        supervisor: (get supervisor employee-data),
        hire-date: (get hire-date employee-data),
        total-goals: (get total-goals employee-data),
        completed-goals: (get completed-goals employee-data),
        current-rating: overall-rating,
        performance-score: goal-achievement-score,
        last-review: stacks-block-height,
        next-review: (+ stacks-block-height u26280), ;; Next review in 6 months
        promotion-eligible: (and promotion-recommendation 
                                (check-promotion-eligibility employee (+ (get level employee-data) u1))),
        active: (get active employee-data)
      }
    )
    
    (var-set next-review-id (+ review-id u1))
    (ok review-id)
  )
)

;; Read-only functions

;; Get employee profile
(define-read-only (get-employee (employee-id principal))
  (map-get? employee-profiles { employee-id: employee-id })
)

;; Get department details
(define-read-only (get-department (department-id uint))
  (map-get? departments { department-id: department-id })
)

;; Get goal details
(define-read-only (get-goal (goal-id uint))
  (map-get? employee-goals { goal-id: goal-id })
)

;; Get milestone details
(define-read-only (get-milestone (milestone-id uint))
  (map-get? goal-milestones { milestone-id: milestone-id })
)

;; Get performance review
(define-read-only (get-review (review-id uint))
  (map-get? performance-reviews { review-id: review-id })
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-employees: (var-get total-employees),
    total-departments: (- (var-get next-department-id) u1),
    total-goals: (var-get total-goals),
    total-completed-goals: (var-get total-completed-goals),
    goal-completion-rate: (if (> (var-get total-goals) u0)
                            (/ (* (var-get total-completed-goals) u100) (var-get total-goals))
                            u0),
    total-reviews: (- (var-get next-review-id) u1),
    total-milestones: (- (var-get next-milestone-id) u1)
  }
)

;; Get employee performance summary
(define-read-only (get-performance-summary (employee-id principal))
  (match (map-get? employee-profiles { employee-id: employee-id })
    employee-data
      (some {
        performance-score: (get performance-score employee-data),
        current-rating: (get current-rating employee-data),
        total-goals: (get total-goals employee-data),
        completed-goals: (get completed-goals employee-data),
        completion-rate: (if (> (get total-goals employee-data) u0)
                            (/ (* (get completed-goals employee-data) u100) (get total-goals employee-data))
                            u0),
        promotion-eligible: (get promotion-eligible employee-data),
        next-review: (get next-review employee-data)
      })
    none
  )
)

