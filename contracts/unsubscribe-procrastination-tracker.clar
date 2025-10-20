;; title: unsubscribe-procrastination-tracker
;; version: 1.0.0
;; summary: Monitors 847 unwanted subscriptions while creating elaborate filters instead of clicking unsubscribe
;; description: A comprehensive subscription procrastination management system

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-limit-exceeded (err u204))
(define-constant max-subscriptions u847)
(define-constant max-filters u100)
(define-constant max-categories u20)
(define-constant procrastination-multiplier u3)

;; data vars
(define-data-var total-subscriptions uint u0)
(define-data-var total-filters uint u0)
(define-data-var global-procrastination-level uint u1)
(define-data-var filter-complexity-score uint u0)
(define-data-var unsubscribe-avoidance-rate uint u95)
(define-data-var next-subscription-id uint u1)
(define-data-var next-filter-id uint u1)

;; data maps
;; Subscription tracking with detailed procrastination metrics
(define-map subscriptions
  { subscription-id: uint }
  {
    sender-email: (string-ascii 50),
    subject-pattern: (string-ascii 100),
    category: (string-ascii 30),
    frequency: uint,
    annoyance-level: uint,
    first-received: uint,
    last-received: uint,
    times-considered-unsubscribing: uint,
    filters-created-instead: uint,
    procrastination-score: uint,
    complexity-justification: (string-ascii 150)
  }
)

;; Filter rules created instead of unsubscribing
(define-map elaborate-filters
  { filter-id: uint }
  {
    name: (string-ascii 60),
    conditions: (string-ascii 200),
    action: (string-ascii 50),
    target-subscriptions: (list 20 uint),
    complexity-rating: uint,
    time-to-create: uint,
    effectiveness: uint,
    times-modified: uint,
    bypassed-count: uint,
    created-at: uint
  }
)

;; User procrastination statistics
(define-map user-procrastination-stats
  { user: principal }
  {
    total-subscriptions: uint,
    filters-created: uint,
    actual-unsubscribes: uint,
    procrastination-level: uint,
    time-wasted-on-filters: uint,
    complexity-addiction-score: uint,
    last-filter-creation: uint,
    peak-subscription-count: uint
  }
)

;; Category-based subscription management
(define-map subscription-categories
  { category-name: (string-ascii 30) }
  {
    subscription-count: uint,
    avg-annoyance-level: uint,
    total-filters: uint,
    unsubscribe-resistance: uint,
    complexity-preference: uint
  }
)

;; Procrastination justifications and excuses
(define-map procrastination-justifications
  { user: principal, subscription-id: uint }
  {
    excuse-text: (string-ascii 200),
    complexity-rating: uint,
    believability-score: uint,
    times-used: uint,
    last-updated: uint
  }
)

;; Analytics for filter effectiveness vs actual unsubscribing
(define-map effectiveness-analytics
  { period: uint }
  {
    subscriptions-added: uint,
    filters-created: uint,
    actual-unsubscribes: uint,
    time-spent-filtering: uint,
    productivity-loss: uint,
    anxiety-increase: uint
  }
)

;; private functions
;; Helper max function since it's not built-in
(define-private (max-uint (a uint) (b uint))
  (if (> a b) a b)
)

;; Calculate procrastination score based on complexity preference
(define-private (calculate-procrastination-score (filters-created uint) (annoyance-level uint))
  (+ (* filters-created procrastination-multiplier) (* annoyance-level u2))
)

;; Generate sophisticated excuse for not unsubscribing
(define-private (generate-excuse-complexity (subscription-id uint))
  (+ (mod subscription-id u10) u1)
)

;; Update global procrastination metrics
(define-private (update-global-metrics)
  (let ((current-level (var-get global-procrastination-level))
        (filter-count (var-get total-filters)))
    (var-set global-procrastination-level 
      (+ current-level (/ filter-count u10)))
    (ok true)
  )
)

;; Calculate filter complexity based on conditions
(define-private (calculate-filter-complexity (conditions (string-ascii 200)))
  (let ((condition-length (len conditions)))
    (+ u1 (/ condition-length u20))
  )
)

;; Increase user's procrastination addiction score
(define-private (increase-procrastination-addiction (user principal))
  (match (map-get? user-procrastination-stats { user: user })
    existing-stats
    (map-set user-procrastination-stats { user: user }
      (merge existing-stats
        {
          complexity-addiction-score: (+ (get complexity-addiction-score existing-stats) u1),
          procrastination-level: (+ (get procrastination-level existing-stats) u1)
        }
      )
    )
    (map-set user-procrastination-stats { user: user }
      {
        total-subscriptions: u0,
        filters-created: u0,
        actual-unsubscribes: u0,
        procrastination-level: u2,
        time-wasted-on-filters: u0,
        complexity-addiction-score: u2,
        last-filter-creation: u0,
        peak-subscription-count: u0
      }
    )
  )
)

;; Calculate time theoretically saved by unsubscribing vs filter creation
(define-private (calculate-time-waste (filter-creation-time uint) (emails-per-month uint))
  (if (> emails-per-month u0)
    (* filter-creation-time u10)  ;; Time wasted is 10x creation time
    u0
  )
)

;; Update category statistics
(define-private (update-category-stats (category (string-ascii 30)) (annoyance uint))
  (match (map-get? subscription-categories { category-name: category })
    existing-cat
    (let ((new-count (+ (get subscription-count existing-cat) u1))
          (current-avg (get avg-annoyance-level existing-cat)))
      (map-set subscription-categories { category-name: category }
        (merge existing-cat
          {
            subscription-count: new-count,
            avg-annoyance-level: (/ (+ (* current-avg (- new-count u1)) annoyance) new-count)
          }
        )
      )
    )
    (map-set subscription-categories { category-name: category }
      {
        subscription-count: u1,
        avg-annoyance-level: annoyance,
        total-filters: u0,
        unsubscribe-resistance: u5,
        complexity-preference: u3
      }
    )
  )
)

;; public functions
;; Initialize the procrastination tracking system
(define-public (initialize-tracker)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set total-subscriptions u0)
    (var-set total-filters u0)
    (var-set global-procrastination-level u1)
    (var-set filter-complexity-score u0)
    (var-set unsubscribe-avoidance-rate u95)
    (ok "Procrastination tracker initialized - ready to avoid unsubscribing")
  )
)

;; Add a new subscription to track
(define-public (add-subscription
  (sender-email (string-ascii 50))
  (subject-pattern (string-ascii 100))
  (category (string-ascii 30))
  (frequency uint)
  (annoyance-level uint)
  )
  (let (
    (subscription-id (var-get next-subscription-id))
    (current-count (var-get total-subscriptions))
  )
    (asserts! (< current-count max-subscriptions) err-limit-exceeded)
    (asserts! (<= annoyance-level u10) err-invalid-input)
    (asserts! (> (len sender-email) u0) err-invalid-input)
    
    ;; Create subscription record
    (map-set subscriptions { subscription-id: subscription-id }
      {
        sender-email: sender-email,
        subject-pattern: subject-pattern,
        category: category,
        frequency: frequency,
        annoyance-level: annoyance-level,
        first-received: stacks-block-height,
        last-received: stacks-block-height,
        times-considered-unsubscribing: u0,
        filters-created-instead: u0,
        procrastination-score: u0,
        complexity-justification: "Initial subscription - procrastination level: minimal"
      }
    )
    
    ;; Update category statistics
    (update-category-stats category annoyance-level)
    
    ;; Update user stats
    (match (map-get? user-procrastination-stats { user: tx-sender })
      existing-stats
      (map-set user-procrastination-stats { user: tx-sender }
        (merge existing-stats
          {
            total-subscriptions: (+ (get total-subscriptions existing-stats) u1),
            peak-subscription-count: (max-uint (+ (get total-subscriptions existing-stats) u1)
                                               (get peak-subscription-count existing-stats))
          }
        )
      )
      (map-set user-procrastination-stats { user: tx-sender }
        {
          total-subscriptions: u1,
          filters-created: u0,
          actual-unsubscribes: u0,
          procrastination-level: u1,
          time-wasted-on-filters: u0,
          complexity-addiction-score: u1,
          last-filter-creation: u0,
          peak-subscription-count: u1
        }
      )
    )
    
    (var-set total-subscriptions (+ current-count u1))
    (var-set next-subscription-id (+ subscription-id u1))
    
    (ok subscription-id)
  )
)

;; Consider unsubscribing (but create filter instead)
(define-public (consider-unsubscribing (subscription-id uint))
  (match (map-get? subscriptions { subscription-id: subscription-id })
    subscription-data
    (let ((new-consideration-count (+ (get times-considered-unsubscribing subscription-data) u1)))
      ;; Update subscription with increased consideration count
      (map-set subscriptions { subscription-id: subscription-id }
        (merge subscription-data
          {
            times-considered-unsubscribing: new-consideration-count,
            procrastination-score: (calculate-procrastination-score 
                                   (get filters-created-instead subscription-data)
                                   (get annoyance-level subscription-data))
          }
        )
      )
      
      ;; Increase user procrastination addiction
      (increase-procrastination-addiction tx-sender)
      
      (ok "Considered unsubscribing but decided to create a filter instead")
    )
    err-not-found
  )
)

;; Create elaborate filter instead of unsubscribing
(define-public (create-elaborate-filter
  (name (string-ascii 60))
  (conditions (string-ascii 200))
  (action (string-ascii 50))
  (target-subscriptions (list 20 uint))
  (time-to-create uint)
  )
  (let (
    (filter-id (var-get next-filter-id))
    (complexity (calculate-filter-complexity conditions))
  )
    (asserts! (< (var-get total-filters) max-filters) err-limit-exceeded)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len conditions) u10) err-invalid-input)
    
    ;; Create the elaborate filter
    (map-set elaborate-filters { filter-id: filter-id }
      {
        name: name,
        conditions: conditions,
        action: action,
        target-subscriptions: target-subscriptions,
        complexity-rating: complexity,
        time-to-create: time-to-create,
        effectiveness: u0,  ;; Will be proven ineffective
        times-modified: u0,
        bypassed-count: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Update user statistics
    (match (map-get? user-procrastination-stats { user: tx-sender })
      existing-stats
      (map-set user-procrastination-stats { user: tx-sender }
        (merge existing-stats
          {
            filters-created: (+ (get filters-created existing-stats) u1),
            time-wasted-on-filters: (+ (get time-wasted-on-filters existing-stats) time-to-create),
            last-filter-creation: stacks-block-height,
            complexity-addiction-score: (+ (get complexity-addiction-score existing-stats) complexity)
          }
        )
      )
      ;; Should not happen if user added subscriptions first
      (map-set user-procrastination-stats { user: tx-sender }
        {
          total-subscriptions: u0,
          filters-created: u1,
          actual-unsubscribes: u0,
          procrastination-level: u2,
          time-wasted-on-filters: time-to-create,
          complexity-addiction-score: complexity,
          last-filter-creation: stacks-block-height,
          peak-subscription-count: u0
        }
      )
    )
    
    ;; Update target subscriptions with filter creation
    (map update-subscription-with-filter target-subscriptions)
    
    (var-set total-filters (+ (var-get total-filters) u1))
    (var-set next-filter-id (+ filter-id u1))
    (var-set filter-complexity-score (+ (var-get filter-complexity-score) complexity))
    (unwrap! (update-global-metrics) err-invalid-input)
    
    (ok filter-id)
  )
)

;; Helper function to update subscriptions when filter is created
(define-private (update-subscription-with-filter (subscription-id uint))
  (match (map-get? subscriptions { subscription-id: subscription-id })
    subscription-data
    (begin
      (map-set subscriptions { subscription-id: subscription-id }
        (merge subscription-data
          { filters-created-instead: (+ (get filters-created-instead subscription-data) u1) }
        )
      )
      true
    )
    false
  )
)

;; Actually unsubscribe (extremely rare)
(define-public (actually-unsubscribe (subscription-id uint))
  (match (map-get? subscriptions { subscription-id: subscription-id })
    subscription-data
    (begin
      ;; Update user stats with rare unsubscribe
      (match (map-get? user-procrastination-stats { user: tx-sender })
        existing-stats
        (map-set user-procrastination-stats { user: tx-sender }
          (merge existing-stats
            {
              actual-unsubscribes: (+ (get actual-unsubscribes existing-stats) u1),
              total-subscriptions: (- (get total-subscriptions existing-stats) u1)
            }
          )
        )
        ;; Should not happen - create default stats
        (map-set user-procrastination-stats { user: tx-sender }
          {
            total-subscriptions: u0,
            filters-created: u0,
            actual-unsubscribes: u1,
            procrastination-level: u1,
            time-wasted-on-filters: u0,
            complexity-addiction-score: u0,
            last-filter-creation: u0,
            peak-subscription-count: u0
          }
        )
      )
      
      ;; Remove subscription (simulate unsubscribe)
      (map-delete subscriptions { subscription-id: subscription-id })
      (var-set total-subscriptions (- (var-get total-subscriptions) u1))
      
      (ok "Successfully unsubscribed - a miracle has occurred!")
    )
    err-not-found
  )
)

;; Create procrastination justification
(define-public (create-justification
  (subscription-id uint)
  (excuse-text (string-ascii 200))
  )
  (let ((complexity (generate-excuse-complexity subscription-id)))
    (map-set procrastination-justifications { user: tx-sender, subscription-id: subscription-id }
      {
        excuse-text: excuse-text,
        complexity-rating: complexity,
        believability-score: (/ complexity u2),
        times-used: u1,
        last-updated: stacks-block-height
      }
    )
    
    (increase-procrastination-addiction tx-sender)
    
    (ok "Justification created - procrastination level increased")
  )
)

;; read only functions
;; Get subscription details
(define-read-only (get-subscription (subscription-id uint))
  (map-get? subscriptions { subscription-id: subscription-id })
)

;; Get filter details
(define-read-only (get-filter (filter-id uint))
  (map-get? elaborate-filters { filter-id: filter-id })
)

;; Get user procrastination statistics
(define-read-only (get-user-procrastination-stats (user principal))
  (map-get? user-procrastination-stats { user: user })
)

;; Get category statistics
(define-read-only (get-category-stats (category-name (string-ascii 30)))
  (map-get? subscription-categories { category-name: category-name })
)

;; Get global system metrics
(define-read-only (get-system-metrics)
  {
    total-subscriptions: (var-get total-subscriptions),
    total-filters: (var-get total-filters),
    global-procrastination-level: (var-get global-procrastination-level),
    filter-complexity-score: (var-get filter-complexity-score),
    unsubscribe-avoidance-rate: (var-get unsubscribe-avoidance-rate),
    max-subscriptions: max-subscriptions
  }
)

;; Get procrastination justification
(define-read-only (get-justification (user principal) (subscription-id uint))
  (map-get? procrastination-justifications { user: user, subscription-id: subscription-id })
)

;; Calculate procrastination efficiency (inverse of actual productivity)
(define-read-only (calculate-procrastination-efficiency (user principal))
  (match (map-get? user-procrastination-stats { user: user })
    stats
    (let (
      (filters-created (get filters-created stats))
      (actual-unsubscribes (get actual-unsubscribes stats))
      (user-total-subscriptions (get total-subscriptions stats))
    )
      (if (> user-total-subscriptions u0)
        {
          procrastination-rate: (/ (* filters-created u100) user-total-subscriptions),
          efficiency-score: (/ (* (get time-wasted-on-filters stats) u100) user-total-subscriptions),
          complexity-addiction: (get complexity-addiction-score stats)
        }
        { procrastination-rate: u0, efficiency-score: u0, complexity-addiction: u0 }
      )
    )
    { procrastination-rate: u0, efficiency-score: u0, complexity-addiction: u0 }
  )
)

