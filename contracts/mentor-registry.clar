;; Mentor Registry Contract
;; Register experienced community members as mentors in various life domains

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u700))
(define-constant ERR_NOT_FOUND (err u701))
(define-constant ERR_ALREADY_REGISTERED (err u702))
(define-constant ERR_INVALID_DATA (err u703))

;; Data Variables
(define-data-var mentor-counter uint u0)
(define-data-var total-mentors uint u0)
(define-data-var verified-mentors uint u0)

;; Data Maps
(define-map mentors
  principal
  {
    name: (string-ascii 100),
    bio: (string-ascii 500),
    expertise-areas: (list 10 (string-ascii 50)),
    years-experience: uint,
    availability-hours: uint,
    max-mentees: uint,
    current-mentees: uint,
    registration-date: uint,
    verified: bool,
    rating: uint,
    total-sessions: uint
  }
)

(define-map mentor-skills
  {mentor: principal, skill: (string-ascii 50)}
  {
    proficiency-level: uint,
    years-practicing: uint,
    certifications: (list 5 (string-ascii 100)),
    endorsements: uint
  }
)

(define-map mentor-availability
  principal
  {
    weekly-schedule: (list 7 bool),
    preferred-times: (list 10 (string-ascii 20)),
    location-preference: (string-ascii 100),
    online-available: bool,
    booking-calendar: (list 30 uint)
  }
)

(define-map mentor-reviews
  {mentor: principal, reviewer: principal}
  {
    rating: uint,
    review-text: (string-ascii 500),
    review-date: uint,
    session-count: uint
  }
)

;; Public Functions
(define-public (register-mentor (name (string-ascii 100)) (bio (string-ascii 500)) (expertise (list 10 (string-ascii 50))) (experience uint) (availability uint) (max-mentees uint))
  (begin
    (asserts! (is-none (map-get? mentors tx-sender)) ERR_ALREADY_REGISTERED)
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    
    (map-set mentors tx-sender
      {
        name: name,
        bio: bio,
        expertise-areas: expertise,
        years-experience: experience,
        availability-hours: availability,
        max-mentees: max-mentees,
        current-mentees: u0,
        registration-date: block-height,
        verified: false,
        rating: u0,
        total-sessions: u0
      }
    )
    
    (var-set mentor-counter (+ (var-get mentor-counter) u1))
    (var-set total-mentors (+ (var-get total-mentors) u1))
    
    (ok true)
  )
)

(define-public (verify-mentor (mentor principal))
  (let
    (
      (mentor-info (unwrap! (map-get? mentors mentor) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set mentors mentor
      (merge mentor-info { verified: true })
    )
    
    (var-set verified-mentors (+ (var-get verified-mentors) u1))
    (ok true)
  )
)

(define-public (add-mentor-skill (skill (string-ascii 50)) (proficiency uint) (years uint) (certs (list 5 (string-ascii 100))))
  (let
    (
      (mentor-exists (is-some (map-get? mentors tx-sender)))
    )
    (asserts! mentor-exists ERR_NOT_FOUND)
    (asserts! (<= proficiency u100) ERR_INVALID_DATA)
    
    (map-set mentor-skills {mentor: tx-sender, skill: skill}
      {
        proficiency-level: proficiency,
        years-practicing: years,
        certifications: certs,
        endorsements: u0
      }
    )
    
    (ok true)
  )
)

(define-public (update-availability (schedule (list 7 bool)) (times (list 10 (string-ascii 20))) (location (string-ascii 100)) (online bool))
  (let
    (
      (mentor-exists (is-some (map-get? mentors tx-sender)))
    )
    (asserts! mentor-exists ERR_NOT_FOUND)
    
    (map-set mentor-availability tx-sender
      {
        weekly-schedule: schedule,
        preferred-times: times,
        location-preference: location,
        online-available: online,
        booking-calendar: (list)
      }
    )
    
    (ok true)
  )
)

(define-public (submit-mentor-review (mentor principal) (rating uint) (review (string-ascii 500)))
  (let
    (
      (mentor-info (unwrap! (map-get? mentors mentor) ERR_NOT_FOUND))
      (current-rating (get rating mentor-info))
      (total-sessions (get total-sessions mentor-info))
      (new-rating (if (> total-sessions u0) 
                    (/ (+ (* current-rating total-sessions) rating) (+ total-sessions u1))
                    rating))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_DATA)
    
    (map-set mentor-reviews {mentor: mentor, reviewer: tx-sender}
      {
        rating: rating,
        review-text: review,
        review-date: block-height,
        session-count: u1
      }
    )
    
    (map-set mentors mentor
      (merge mentor-info 
        { 
          rating: new-rating,
          total-sessions: (+ total-sessions u1)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (endorse-skill (mentor principal) (skill (string-ascii 50)))
  (let
    (
      (skill-info (unwrap! (map-get? mentor-skills {mentor: mentor, skill: skill}) ERR_NOT_FOUND))
    )
    (map-set mentor-skills {mentor: mentor, skill: skill}
      (merge skill-info { endorsements: (+ (get endorsements skill-info) u1) })
    )
    
    (ok true)
  )
)

(define-public (update-mentee-count (mentor principal) (increment bool))
  (let
    (
      (mentor-info (unwrap! (map-get? mentors mentor) ERR_NOT_FOUND))
      (current-count (get current-mentees mentor-info))
      (new-count (if increment (+ current-count u1) (- current-count u1)))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender mentor)) ERR_UNAUTHORIZED)
    
    (map-set mentors mentor
      (merge mentor-info { current-mentees: new-count })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-mentor-profile (mentor principal))
  (map-get? mentors mentor)
)

(define-read-only (get-mentor-skills (mentor principal) (skill (string-ascii 50)))
  (map-get? mentor-skills {mentor: mentor, skill: skill})
)

(define-read-only (get-mentor-availability (mentor principal))
  (map-get? mentor-availability mentor)
)

(define-read-only (get-mentor-review (mentor principal) (reviewer principal))
  (map-get? mentor-reviews {mentor: mentor, reviewer: reviewer})
)

(define-read-only (get-registry-stats)
  {
    total-mentors: (var-get total-mentors),
    verified-mentors: (var-get verified-mentors),
    mentor-counter: (var-get mentor-counter)
  }
)

(define-read-only (check-mentor-capacity (mentor principal))
  (let
    (
      (mentor-info (map-get? mentors mentor))
    )
    (match mentor-info
      info-data
        (some {
          mentor: mentor,
          current-load: (get current-mentees info-data),
          max-capacity: (get max-mentees info-data),
          available-slots: (- (get max-mentees info-data) (get current-mentees info-data)),
          accepting-mentees: (< (get current-mentees info-data) (get max-mentees info-data))
        })
      none
    )
  )
)
