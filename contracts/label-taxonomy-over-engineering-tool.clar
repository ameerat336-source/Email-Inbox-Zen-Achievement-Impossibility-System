;; title: label-taxonomy-over-engineering-tool
;; version: 1.0.0
;; summary: Creates 156 Gmail labels for emails that will never be properly filed
;; description: A sophisticated over-engineering solution for email anxiety management

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-limit-exceeded (err u104))
(define-constant max-labels u156)
(define-constant max-subcategories u10)
(define-constant max-priority u5)

;; data vars
(define-data-var total-labels uint u0)
(define-data-var anxiety-level uint u1)
(define-data-var procrastination-score uint u0)
(define-data-var organizational-complexity uint u1)
(define-data-var next-rule-id uint u1)

;; data maps
;; Label structure with hierarchical taxonomy
(define-map labels
  { label-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    subcategory: (string-ascii 30),
    priority: uint,
    color-code: (string-ascii 7),
    usage-count: uint,
    created-at: uint,
    anxiety-weight: uint,
    sophistication-level: uint,
    parent-label: (optional uint)
  }
)

;; Category management for over-engineering
(define-map categories
  { category-name: (string-ascii 30) }
  {
    label-count: uint,
    sophistication-multiplier: uint,
    anxiety-coefficient: uint,
    created-at: uint,
    complexity-score: uint
  }
)

;; Usage statistics for procrastination tracking
(define-map usage-stats
  { user: principal, label-id: uint }
  {
    times-considered: uint,
    times-actually-used: uint,
    procrastination-events: uint,
    last-interaction: uint,
    efficiency-rating: uint
  }
)

;; Anxiety tracking per user
(define-map user-anxiety
  { user: principal }
  {
    current-level: uint,
    peak-level: uint,
    labels-created: uint,
    labels-actually-used: uint,
    organizational-attempts: uint,
    system-complexity: uint
  }
)

;; Filter rules for sophisticated procrastination
(define-map filter-rules
  { rule-id: uint }
  {
    name: (string-ascii 40),
    conditions: (string-ascii 100),
    target-labels: (list 10 uint),
    complexity-rating: uint,
    effectiveness: uint,
    times-bypassed: uint
  }
)

;; private functions
;; Calculate anxiety multiplier based on system complexity
(define-private (calculate-anxiety-multiplier (complexity uint))
  (+ u1 (/ (* complexity u3) u10))
)

;; Generate sophisticated label name based on category and subcategory
(define-private (generate-sophisticated-name (category (string-ascii 30)) (subcategory (string-ascii 30)))
  (concat (concat category "-") subcategory)
)

;; Update organizational complexity score
(define-private (update-complexity-score)
  (let ((current-complexity (var-get organizational-complexity))
        (label-count (var-get total-labels)))
    (var-set organizational-complexity 
      (+ current-complexity 
        (/ (* label-count u2) u10)))
    (ok true)
  )
)

;; Calculate procrastination efficiency
(define-private (calculate-efficiency (considered uint) (used uint))
  (if (> considered u0)
    (/ (* u100 used) considered)
    u0
  )
)

;; Increase anxiety level based on system usage
(define-private (increase-anxiety-level (user principal))
  (match (map-get? user-anxiety { user: user })
    existing-anxiety
    (map-set user-anxiety { user: user }
      (merge existing-anxiety 
        { current-level: (+ (get current-level existing-anxiety) u1) }
      )
    )
    (map-set user-anxiety { user: user }
      {
        current-level: u2,
        peak-level: u2,
        labels-created: u0,
        labels-actually-used: u0,
        organizational-attempts: u1,
        system-complexity: u1
      }
    )
  )
)

;; Generate color code based on complexity
(define-private (generate-color-code (complexity uint))
  (if (<= complexity u2)
    "#90EE90"  ;; Light green for low complexity
    (if (<= complexity u4)
      "#FFD700"  ;; Gold for medium complexity
      "#FF6B6B"  ;; Red for high complexity
    )
  )
)

;; public functions
;; Initialize the sophisticated label taxonomy system
(define-public (initialize-system)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set total-labels u0)
    (var-set anxiety-level u1)
    (var-set procrastination-score u0)
    (var-set organizational-complexity u1)
    (ok "System initialized with maximum sophistication")
  )
)

;; Create a new label with sophisticated categorization
(define-public (create-label 
  (name (string-ascii 50))
  (category (string-ascii 30))
  (subcategory (string-ascii 30))
  (priority uint)
  (sophistication-level uint)
  (parent-label (optional uint))
  )
  (let (
    (current-count (var-get total-labels))
    (label-id (+ current-count u1))
    (anxiety-weight (calculate-anxiety-multiplier sophistication-level))
    (color (generate-color-code sophistication-level))
  )
    (asserts! (< current-count max-labels) err-limit-exceeded)
    (asserts! (<= priority max-priority) err-invalid-input)
    (asserts! (> (len name) u0) err-invalid-input)
    
    ;; Create the label with full sophistication
    (map-set labels { label-id: label-id }
      {
        name: name,
        category: category,
        subcategory: subcategory,
        priority: priority,
        color-code: color,
        usage-count: u0,
        created-at: stacks-block-height,
        anxiety-weight: anxiety-weight,
        sophistication-level: sophistication-level,
        parent-label: parent-label
      }
    )
    
    ;; Update category statistics
    (match (map-get? categories { category-name: category })
      existing-cat
      (map-set categories { category-name: category }
        (merge existing-cat 
          { label-count: (+ (get label-count existing-cat) u1) }
        )
      )
      (map-set categories { category-name: category }
        {
          label-count: u1,
          sophistication-multiplier: sophistication-level,
          anxiety-coefficient: anxiety-weight,
          created-at: stacks-block-height,
          complexity-score: u1
        }
      )
    )
    
    (var-set total-labels (+ current-count u1))
    (unwrap! (update-complexity-score) err-invalid-input)
    (increase-anxiety-level tx-sender)
    
    (ok label-id)
  )
)

;; Simulate using a label (increases anxiety)
(define-public (consider-using-label (label-id uint))
  (match (map-get? labels { label-id: label-id })
    label-data
    (begin
      ;; Update usage statistics
      (match (map-get? usage-stats { user: tx-sender, label-id: label-id })
        existing-stats
        (map-set usage-stats { user: tx-sender, label-id: label-id }
          (merge existing-stats 
            { 
              times-considered: (+ (get times-considered existing-stats) u1),
              procrastination-events: (+ (get procrastination-events existing-stats) u1),
              last-interaction: stacks-block-height
            }
          )
        )
        (map-set usage-stats { user: tx-sender, label-id: label-id }
          {
            times-considered: u1,
            times-actually-used: u0,
            procrastination-events: u1,
            last-interaction: stacks-block-height,
            efficiency-rating: u0
          }
        )
      )
      
      (increase-anxiety-level tx-sender)
      (ok "Label considered but not actually used - anxiety increased")
    )
    err-not-found
  )
)

;; Actually use a label (rare occurrence)
(define-public (actually-use-label (label-id uint))
  (match (map-get? labels { label-id: label-id })
    label-data
    (begin
      ;; Update label usage count
      (map-set labels { label-id: label-id }
        (merge label-data 
          { usage-count: (+ (get usage-count label-data) u1) }
        )
      )
      
      ;; Update user statistics
      (match (map-get? usage-stats { user: tx-sender, label-id: label-id })
        existing-stats
        (let ((new-used (+ (get times-actually-used existing-stats) u1))
              (considered (get times-considered existing-stats)))
          (map-set usage-stats { user: tx-sender, label-id: label-id }
            (merge existing-stats 
              { 
                times-actually-used: new-used,
                last-interaction: stacks-block-height,
                efficiency-rating: (calculate-efficiency considered new-used)
              }
            )
          )
        )
        (map-set usage-stats { user: tx-sender, label-id: label-id }
          {
            times-considered: u1,
            times-actually-used: u1,
            procrastination-events: u0,
            last-interaction: stacks-block-height,
            efficiency-rating: u100
          }
        )
      )
      
      (ok "Label actually used - a rare achievement")
    )
    err-not-found
  )
)

;; Create sophisticated filter rule
(define-public (create-filter-rule
  (name (string-ascii 40))
  (conditions (string-ascii 100))
  (target-labels (list 10 uint))
  (complexity-rating uint)
  )
  (let ((rule-id (var-get next-rule-id)))
    (map-set filter-rules { rule-id: rule-id }
      {
        name: name,
        conditions: conditions,
        target-labels: target-labels,
        complexity-rating: complexity-rating,
        effectiveness: u0,
        times-bypassed: u0
      }
    )
    
    (var-set next-rule-id (+ rule-id u1))
    (var-set procrastination-score (+ (var-get procrastination-score) complexity-rating))
    
    (ok rule-id)
  )
)

;; read only functions
;; Get label information
(define-read-only (get-label (label-id uint))
  (map-get? labels { label-id: label-id })
)

;; Get category statistics
(define-read-only (get-category-stats (category-name (string-ascii 30)))
  (map-get? categories { category-name: category-name })
)

;; Get user anxiety level
(define-read-only (get-user-anxiety (user principal))
  (map-get? user-anxiety { user: user })
)

;; Get system complexity metrics
(define-read-only (get-system-metrics)
  {
    total-labels: (var-get total-labels),
    anxiety-level: (var-get anxiety-level),
    procrastination-score: (var-get procrastination-score),
    organizational-complexity: (var-get organizational-complexity),
    max-labels: max-labels
  }
)

;; Get usage efficiency for a specific label and user
(define-read-only (get-usage-efficiency (user principal) (label-id uint))
  (map-get? usage-stats { user: user, label-id: label-id })
)

