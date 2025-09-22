;; Relationship Tracking Contract
;; Track mentorship relationships and measure outcomes and satisfaction

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u900))
(define-constant ERR_NOT_FOUND (err u901))
(define-constant ERR_INVALID_SESSION (err u902))
(define-constant ERR_RELATIONSHIP_INACTIVE (err u903))

;; Data Variables
(define-data-var session-counter uint u0)
(define-data-var total-sessions uint u0)
(define-data-var successful-relationships uint u0)

;; Data Maps
(define-map mentorship-sessions
  uint
  {
    mentee: principal,
    mentor: principal,
    session-date: uint,
    duration-minutes: uint,
    topics-covered: (list 5 (string-ascii 100)),
    mentee-notes: (string-ascii 500),
    mentor-notes: (string-ascii 500),
    progress-rating: uint,
    next-session-date: (optional uint)
  }
)

(define-map relationship-milestones
  {mentee: principal, mentor: principal, milestone-id: uint}
  {
    milestone-description: (string-ascii 200),
    target-date: uint,
    completion-date: (optional uint),
    completion-status: (string-ascii 20),
    success-metric: (string-ascii 100),
    achieved-value: (optional uint)
  }
)

(define-map satisfaction-surveys
  {participant: principal, relationship-id: uint, survey-date: uint}
  {
    overall-satisfaction: uint,
    communication-rating: uint,
    goal-progress-rating: uint,
    mentor-effectiveness: uint,
    would-recommend: bool,
    feedback-text: (string-ascii 500),
    improvement-suggestions: (string-ascii 300)
  }
)

(define-map relationship-outcomes
  {mentee: principal, mentor: principal}
  {
    total-sessions: uint,
    relationship-duration: uint,
    goals-achieved: uint,
    total-goals: uint,
    average-satisfaction: uint,
    completion-status: (string-ascii 20),
    success-score: uint,
    impact-measurement: (string-ascii 300)
  }
)

(define-map progress-tracking
  {mentee: principal, goal-id: uint}
  {
    goal-description: (string-ascii 200),
    initial-assessment: uint,
    current-progress: uint,
    target-completion: uint,
    last-updated: uint,
    milestone-count: uint,
    mentor-assessment: uint
  }
)

;; Public Functions
(define-public (log-mentorship-session (mentor principal) (duration uint) (topics (list 5 (string-ascii 100))) (mentee-notes (string-ascii 500)) (progress-rating uint) (next-session (optional uint)))
  (let
    (
      (session-id (+ (var-get session-counter) u1))
    )
    (asserts! (> duration u0) ERR_INVALID_SESSION)
    (asserts! (and (>= progress-rating u1) (<= progress-rating u10)) ERR_INVALID_SESSION)
    
    (map-set mentorship-sessions session-id
      {
        mentee: tx-sender,
        mentor: mentor,
        session-date: block-height,
        duration-minutes: duration,
        topics-covered: topics,
        mentee-notes: mentee-notes,
        mentor-notes: "",
        progress-rating: progress-rating,
        next-session-date: next-session
      }
    )
    
    (var-set session-counter session-id)
    (var-set total-sessions (+ (var-get total-sessions) u1))
    
    (ok session-id)
  )
)

(define-public (add-mentor-notes (session-id uint) (notes (string-ascii 500)))
  (let
    (
      (session (unwrap! (map-get? mentorship-sessions session-id) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get mentor session)) ERR_UNAUTHORIZED)
    
    (map-set mentorship-sessions session-id
      (merge session { mentor-notes: notes })
    )
    
    (ok true)
  )
)

(define-public (create-milestone (mentor principal) (milestone-id uint) (description (string-ascii 200)) (target-date uint) (metric (string-ascii 100)))
  (begin
    (map-set relationship-milestones {mentee: tx-sender, mentor: mentor, milestone-id: milestone-id}
      {
        milestone-description: description,
        target-date: target-date,
        completion-date: none,
        completion-status: "pending",
        success-metric: metric,
        achieved-value: none
      }
    )
    
    (ok true)
  )
)

(define-public (complete-milestone (mentor principal) (milestone-id uint) (achieved-value uint))
  (let
    (
      (milestone (unwrap! (map-get? relationship-milestones {mentee: tx-sender, mentor: mentor, milestone-id: milestone-id}) ERR_NOT_FOUND))
    )
    (map-set relationship-milestones {mentee: tx-sender, mentor: mentor, milestone-id: milestone-id}
      (merge milestone
        {
          completion-date: (some block-height),
          completion-status: "completed",
          achieved-value: (some achieved-value)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (submit-satisfaction-survey (mentor principal) (relationship-id uint) (overall uint) (communication uint) (goal-progress uint) (effectiveness uint) (recommend bool) (feedback (string-ascii 500)) (suggestions (string-ascii 300)))
  (begin
    (asserts! (and (>= overall u1) (<= overall u5)) ERR_INVALID_SESSION)
    (asserts! (and (>= communication u1) (<= communication u5)) ERR_INVALID_SESSION)
    
    (map-set satisfaction-surveys {participant: tx-sender, relationship-id: relationship-id, survey-date: block-height}
      {
        overall-satisfaction: overall,
        communication-rating: communication,
        goal-progress-rating: goal-progress,
        mentor-effectiveness: effectiveness,
        would-recommend: recommend,
        feedback-text: feedback,
        improvement-suggestions: suggestions
      }
    )
    
    (ok true)
  )
)

(define-public (track-goal-progress (goal-id uint) (description (string-ascii 200)) (current-progress uint) (target uint))
  (begin
    (asserts! (<= current-progress u100) ERR_INVALID_SESSION)
    
    (map-set progress-tracking {mentee: tx-sender, goal-id: goal-id}
      {
        goal-description: description,
        initial-assessment: u0,
        current-progress: current-progress,
        target-completion: target,
        last-updated: block-height,
        milestone-count: u0,
        mentor-assessment: u0
      }
    )
    
    (ok true)
  )
)

(define-public (finalize-relationship (mentee principal) (goals-achieved uint) (total-goals uint) (avg-satisfaction uint) (status (string-ascii 20)) (impact (string-ascii 300)))
  (let
    (
      (session-count (get-relationship-session-count mentee tx-sender))
      (success-score (calculate-success-score goals-achieved total-goals avg-satisfaction))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender mentee)) ERR_UNAUTHORIZED)
    
    (map-set relationship-outcomes {mentee: mentee, mentor: tx-sender}
      {
        total-sessions: session-count,
        relationship-duration: u0, ;; Would calculate based on first/last session
        goals-achieved: goals-achieved,
        total-goals: total-goals,
        average-satisfaction: avg-satisfaction,
        completion-status: status,
        success-score: success-score,
        impact-measurement: impact
      }
    )
    
    (if (is-eq status "successful")
      (var-set successful-relationships (+ (var-get successful-relationships) u1))
      true
    )
    
    (ok true)
  )
)

;; Private Functions
(define-private (calculate-success-score (achieved uint) (total uint) (satisfaction uint))
  (let
    (
      (achievement-rate (if (> total u0) (/ (* achieved u100) total) u0))
      (satisfaction-weight (* satisfaction u20))
    )
    (/ (+ achievement-rate satisfaction-weight) u2)
  )
)

(define-private (get-relationship-session-count (mentee principal) (mentor principal))
  ;; Simplified - would iterate through sessions to count
  u10
)

;; Read-only Functions
(define-read-only (get-mentorship-session (session-id uint))
  (map-get? mentorship-sessions session-id)
)

(define-read-only (get-relationship-milestone (mentee principal) (mentor principal) (milestone-id uint))
  (map-get? relationship-milestones {mentee: mentee, mentor: mentor, milestone-id: milestone-id})
)

(define-read-only (get-satisfaction-survey (participant principal) (relationship-id uint) (survey-date uint))
  (map-get? satisfaction-surveys {participant: participant, relationship-id: relationship-id, survey-date: survey-date})
)

(define-read-only (get-relationship-outcome (mentee principal) (mentor principal))
  (map-get? relationship-outcomes {mentee: mentee, mentor: mentor})
)

(define-read-only (get-goal-progress (mentee principal) (goal-id uint))
  (map-get? progress-tracking {mentee: mentee, goal-id: goal-id})
)

(define-read-only (get-tracking-stats)
  {
    total-sessions: (var-get total-sessions),
    session-counter: (var-get session-counter),
    successful-relationships: (var-get successful-relationships)
  }
)

(define-read-only (calculate-relationship-health (mentee principal) (mentor principal))
  ;; Simplified health calculation based on session frequency and satisfaction
  (some {health-score: u75, status: "good", recommendations: "continue-current-approach"})
)
