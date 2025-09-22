;; Mentee Matching Contract
;; Match mentees with appropriate mentors based on goals and compatibility

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u800))
(define-constant ERR_NOT_FOUND (err u801))
(define-constant ERR_INVALID_MATCH (err u802))
(define-constant ERR_ALREADY_MATCHED (err u803))

;; Data Variables
(define-data-var match-counter uint u0)
(define-data-var successful-matches uint u0)
(define-data-var pending-requests uint u0)

;; Data Maps
(define-map mentee-requests
  principal
  {
    goals: (list 5 (string-ascii 100)),
    preferred-skills: (list 10 (string-ascii 50)),
    availability: (string-ascii 200),
    experience-level: (string-ascii 20),
    preferred-mentor-type: (string-ascii 100),
    request-date: uint,
    status: (string-ascii 20),
    urgency-level: uint
  }
)

(define-map mentor-matches
  uint
  {
    mentee: principal,
    mentor: principal,
    match-score: uint,
    match-date: uint,
    compatibility-factors: (list 5 (string-ascii 50)),
    status: (string-ascii 20),
    approved-by-mentor: bool,
    approved-by-mentee: bool
  }
)

(define-map active-relationships
  {mentee: principal, mentor: principal}
  {
    start-date: uint,
    relationship-type: (string-ascii 30),
    goals-progress: (list 5 uint),
    session-frequency: (string-ascii 20),
    last-interaction: uint,
    status: (string-ascii 20)
  }
)

(define-map matching-preferences
  principal
  {
    preferred-mentor-attributes: (list 10 (string-ascii 50)),
    deal-breakers: (list 5 (string-ascii 50)),
    communication-style: (string-ascii 30),
    meeting-preference: (string-ascii 30),
    geographic-preference: (string-ascii 100)
  }
)

;; Public Functions
(define-public (submit-mentee-request (goals (list 5 (string-ascii 100))) (skills (list 10 (string-ascii 50))) (availability (string-ascii 200)) (experience (string-ascii 20)) (mentor-type (string-ascii 100)) (urgency uint))
  (begin
    (asserts! (is-none (map-get? mentee-requests tx-sender)) ERR_ALREADY_MATCHED)
    (asserts! (> (len goals) u0) ERR_INVALID_MATCH)
    
    (map-set mentee-requests tx-sender
      {
        goals: goals,
        preferred-skills: skills,
        availability: availability,
        experience-level: experience,
        preferred-mentor-type: mentor-type,
        request-date: block-height,
        status: "pending",
        urgency-level: urgency
      }
    )
    
    (var-set pending-requests (+ (var-get pending-requests) u1))
    (ok true)
  )
)

(define-public (propose-match (mentee principal) (mentor principal) (compatibility (list 5 (string-ascii 50))))
  (let
    (
      (match-id (+ (var-get match-counter) u1))
      (mentee-request (unwrap! (map-get? mentee-requests mentee) ERR_NOT_FOUND))
      (match-score (calculate-compatibility-score mentee mentor))
    )
    (asserts! (is-eq (get status mentee-request) "pending") ERR_INVALID_MATCH)
    
    (map-set mentor-matches match-id
      {
        mentee: mentee,
        mentor: mentor,
        match-score: match-score,
        match-date: block-height,
        compatibility-factors: compatibility,
        status: "proposed",
        approved-by-mentor: false,
        approved-by-mentee: false
      }
    )
    
    (var-set match-counter match-id)
    (ok match-id)
  )
)

(define-public (approve-match (match-id uint) (is-mentor bool))
  (let
    (
      (match-info (unwrap! (map-get? mentor-matches match-id) ERR_NOT_FOUND))
      (is-authorized (or (and is-mentor (is-eq tx-sender (get mentor match-info)))
                         (and (not is-mentor) (is-eq tx-sender (get mentee match-info)))))
    )
    (asserts! is-authorized ERR_UNAUTHORIZED)
    
    (if is-mentor
      (map-set mentor-matches match-id
        (merge match-info { approved-by-mentor: true })
      )
      (map-set mentor-matches match-id
        (merge match-info { approved-by-mentee: true })
      )
    )
    
    ;; Check if both parties have approved
    (let
      (
        (updated-match (unwrap! (map-get? mentor-matches match-id) ERR_NOT_FOUND))
        (both-approved (and (get approved-by-mentor updated-match) (get approved-by-mentee updated-match)))
      )
      (if both-approved
        (begin
          (finalize-match match-id)
          (ok true)
        )
        (ok false)
      )
    )
  )
)

(define-public (set-mentee-preferences (attributes (list 10 (string-ascii 50))) (deal-breakers (list 5 (string-ascii 50))) (communication (string-ascii 30)) (meeting (string-ascii 30)) (location (string-ascii 100)))
  (begin
    (map-set matching-preferences tx-sender
      {
        preferred-mentor-attributes: attributes,
        deal-breakers: deal-breakers,
        communication-style: communication,
        meeting-preference: meeting,
        geographic-preference: location
      }
    )
    
    (ok true)
  )
)

(define-public (update-relationship-status (mentor principal) (status (string-ascii 20)))
  (let
    (
      (relationship (unwrap! (map-get? active-relationships {mentee: tx-sender, mentor: mentor}) ERR_NOT_FOUND))
    )
    (map-set active-relationships {mentee: tx-sender, mentor: mentor}
      (merge relationship { status: status, last-interaction: block-height })
    )
    
    (ok true)
  )
)

;; Private Functions
(define-private (finalize-match (match-id uint))
  (begin
    (var-set successful-matches (+ (var-get successful-matches) u1))
    (var-set pending-requests (- (var-get pending-requests) u1))
    true
  )
)

(define-private (calculate-compatibility-score (mentee principal) (mentor principal))
  ;; Simplified scoring - in practice would be more sophisticated
  u85
)

;; Read-only Functions
(define-read-only (get-mentee-request (mentee principal))
  (map-get? mentee-requests mentee)
)

(define-read-only (get-match-info (match-id uint))
  (map-get? mentor-matches match-id)
)

(define-read-only (get-active-relationship (mentee principal) (mentor principal))
  (map-get? active-relationships {mentee: mentee, mentor: mentor})
)

(define-read-only (get-mentee-preferences (mentee principal))
  (map-get? matching-preferences mentee)
)

(define-read-only (get-matching-stats)
  {
    total-matches: (var-get match-counter),
    successful-matches: (var-get successful-matches),
    pending-requests: (var-get pending-requests)
  }
)

(define-read-only (find-potential-mentors (mentee principal))
  ;; Simplified - would implement complex matching logic
  (some {recommended-mentors: u0, match-quality: u0})
)
