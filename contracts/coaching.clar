
(define-constant COACH tx-sender)
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-INVALID-RATING u3)

(define-map coaching-sessions
  {session-id: uint}
  {leader: principal, session-date: uint, topics: (string-ascii 200)})

(define-map development-goals
  {goal-id: uint}
  {leader: principal, goal-description: (string-ascii 200), target-date: uint, status: (string-ascii 20)})

(define-map skill-assessments
  {assessment-id: uint}
  {leader: principal, skill-area: (string-ascii 100), proficiency-level: uint})

(define-map effectiveness-metrics
  {metric-id: uint}
  {leader: principal, rating: uint, feedback: (string-ascii 300)})

(define-data-var session-counter uint u0)
(define-data-var goal-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var metric-counter uint u0)

(define-public (schedule-coaching-session (topics (string-ascii 200)))
  (let ((session-id (+ (var-get session-counter) u1)))
    (begin
      (map-set coaching-sessions
        {session-id: session-id}
        {leader: tx-sender, session-date: u0, topics: topics})
      (var-set session-counter session-id)
      (ok session-id))))

(define-public (create-development-goal (goal-description (string-ascii 200)) (target-date uint))
  (let ((goal-id (+ (var-get goal-counter) u1)))
    (begin
      (map-set development-goals
        {goal-id: goal-id}
        {leader: tx-sender, goal-description: goal-description, target-date: target-date, status: "active"})
      (var-set goal-counter goal-id)
      (ok goal-id))))

(define-public (record-skill-assessment (leader principal) (skill-area (string-ascii 100)) (proficiency uint))
  (if (is-eq tx-sender COACH)
    (if (<= proficiency u10)
      (let ((assessment-id (+ (var-get assessment-counter) u1)))
        (begin
          (map-set skill-assessments
            {assessment-id: assessment-id}
            {leader: leader, skill-area: skill-area, proficiency-level: proficiency})
          (var-set assessment-counter assessment-id)
          (ok assessment-id)))
      (err ERR-INVALID-RATING))
    (err ERR-UNAUTHORIZED)))

(define-public (submit-effectiveness-feedback (leader principal) (rating uint) (feedback (string-ascii 300)))
  (if (is-eq tx-sender COACH)
    (if (<= rating u5)
      (let ((metric-id (+ (var-get metric-counter) u1)))
        (begin
          (map-set effectiveness-metrics
            {metric-id: metric-id}
            {leader: leader, rating: rating, feedback: feedback})
          (var-set metric-counter metric-id)
          (ok metric-id)))
      (err ERR-INVALID-RATING))
    (err ERR-UNAUTHORIZED)))

(define-public (update-goal-status (goal-id uint) (new-status (string-ascii 20)))
  (let ((goal (map-get? development-goals {goal-id: goal-id})))
    (match goal
      current-goal
        (begin
          (map-set development-goals
            {goal-id: goal-id}
            {leader: (get leader current-goal),
             goal-description: (get goal-description current-goal),
             target-date: (get target-date current-goal),
             status: new-status})
          (ok true))
      (err ERR-NOT-FOUND))))

(define-read-only (get-coaching-session (session-id uint))
  (map-get? coaching-sessions {session-id: session-id}))

(define-read-only (get-development-goal (goal-id uint))
  (map-get? development-goals {goal-id: goal-id}))

(define-read-only (get-skill-assessment (assessment-id uint))
  (map-get? skill-assessments {assessment-id: assessment-id}))

(define-read-only (get-effectiveness-metric (metric-id uint))
  (map-get? effectiveness-metrics {metric-id: metric-id}))

(define-read-only (get-session-count)
  (var-get session-counter))

(define-read-only (get-goal-count)
  (var-get goal-counter))

(define-read-only (get-assessment-count)
  (var-get assessment-counter))

(define-read-only (get-metric-count)
  (var-get metric-counter))

