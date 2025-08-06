;; ============================================================================
;; EXERCISE BUDDY FINDER SYSTEM
;; ============================================================================
;; A decentralized fitness partner matching system with workout scheduling
;; and progress tracking capabilities.

;; ==========================================================================
;; CONTRACT 1: USER PROFILES & MATCHING
;; ==========================================================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROFILE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PARAMETERS (err u102))
(define-constant ERR-PROFILE-EXISTS (err u103))

;; Data variables
(define-data-var contract-owner principal tx-sender)

;; User profile structure
(define-map user-profiles
  { user: principal }
  {
    name: (string-utf8 50),
    fitness-level: uint,  ;; 1-5 scale (beginner to expert)
    preferred-activities: (list 5 (string-ascii 20)),
    availability: (list 7 uint),  ;; Days of week (0-6, Sunday-Saturday)
    location: (string-utf8 100),
    goals: (string-utf8 200),
    created-at: uint,
    active: bool
  }
)

;; Match preferences
(define-map match-preferences
  { user: principal }
  {
    min-fitness-level: uint,
    max-fitness-level: uint,
    preferred-partner-count: uint,
    max-distance: uint,  ;; In kilometers
    activity-types: (list 5 (string-ascii 20))
  }
)

;; Buddy connections
(define-map buddy-connections
  { requester: principal, target: principal }
  {
    status: (string-ascii 10),  ;; "pending", "accepted", "declined"
    created-at: uint,
    message: (string-utf8 200)
  }
)

;; User statistics
(define-map user-stats
  { user: principal }
  {
    total-workouts: uint,
    total-partners: uint,
    average-rating: uint,  ;; Out of 100
    last-active: uint
  }
)

;; Read-only functions

(define-read-only (get-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-match-preferences (user principal))
  (map-get? match-preferences { user: user })
)

(define-read-only (get-buddy-connection (requester principal) (target principal))
  (map-get? buddy-connections { requester: requester, target: target })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats { user: user })
)

(define-read-only (is-profile-complete (user principal))
  (match (get-profile user)
    profile (and
              (> (len (get name profile)) u0)
              (> (get fitness-level profile) u0)
              (<= (get fitness-level profile) u5)
              (> (len (get preferred-activities profile)) u0))
    false
  )
)

;; Utility functions (no dependencies)
(define-read-only (min (a uint) (b uint))
  (if (< a b) a b)
)

(define-read-only (max (a uint) (b uint))
  (if (> a b) a b)
)

(define-read-only (abs-diff (a uint) (b uint))
  (if (>= a b) (- a b) (- b a))
)

;; Core compatibility calculation functions (ordered to avoid interdependencies)
(define-read-only (count-common-availability-days (avail1 (list 7 uint)) (avail2 (list 7 uint)))
  (+
    (if (and (> (default-to u0 (element-at avail1 u0)) u0) (> (default-to u0 (element-at avail2 u0)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u1)) u0) (> (default-to u0 (element-at avail2 u1)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u2)) u0) (> (default-to u0 (element-at avail2 u2)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u3)) u0) (> (default-to u0 (element-at avail2 u3)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u4)) u0) (> (default-to u0 (element-at avail2 u4)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u5)) u0) (> (default-to u0 (element-at avail2 u5)) u0)) u1 u0)
    (if (and (> (default-to u0 (element-at avail1 u6)) u0) (> (default-to u0 (element-at avail2 u6)) u0)) u1 u0)
  )
)

(define-read-only (calculate-activity-overlap (activities1 (list 5 (string-ascii 20)))
                                             (activities2 (list 5 (string-ascii 20))))
  (if (and (> (len activities1) u0) (> (len activities2) u0))
      (+ u20 (* (min (len activities1) (len activities2)) u5))  ;; Base 20 + 5 per activity
      u0)
)

(define-read-only (calculate-availability-overlap (avail1 (list 7 uint)) (avail2 (list 7 uint)))
  (let (
    (common-days (count-common-availability-days avail1 avail2))
  )
    (if (> common-days u0)
        (+ u15 (* common-days u5))  ;; Base 15 + 5 per common day
        u0)
  )
)

(define-read-only (calculate-compatibility-score (user1 principal) (user2 principal))
  (let (
    (profile1 (unwrap! (get-profile user1) u0))
    (profile2 (unwrap! (get-profile user2) u0))
  )
    (let (
      (fitness-compatibility (if (<= (abs-diff (get fitness-level profile1) (get fitness-level profile2)) u2)
                                 u25 u0))
      (activity-compatibility (calculate-activity-overlap
                                (get preferred-activities profile1)
                                (get preferred-activities profile2)))
      (availability-compatibility (calculate-availability-overlap
                                    (get availability profile1)
                                    (get availability profile2)))
    )
      (+ fitness-compatibility activity-compatibility availability-compatibility)
    )
  )
)

;; Public functions

(define-public (create-profile (name (string-utf8 50))
                              (fitness-level uint)
                              (activities (list 5 (string-ascii 20)))
                              (availability (list 7 uint))
                              (location (string-utf8 100))
                              (goals (string-utf8 200)))
  (let (
    (caller tx-sender)
    (current-height stacks-block-height)
  )
    (asserts! (is-none (get-profile caller)) ERR-PROFILE-EXISTS)
    (asserts! (and (> (len name) u0)
                   (> fitness-level u0)
                   (<= fitness-level u5)
                   (> (len activities) u0)) ERR-INVALID-PARAMETERS)

    (map-set user-profiles
      { user: caller }
      {
        name: name,
        fitness-level: fitness-level,
        preferred-activities: activities,
        availability: availability,
        location: location,
        goals: goals,
        created-at: current-height,
        active: true
      }
    )

    (map-set user-stats
      { user: caller }
      {
        total-workouts: u0,
        total-partners: u0,
        average-rating: u75,  ;; Default starting rating
        last-active: current-height
      }
    )

    (ok true)
  )
)

(define-public (update-profile (name (string-utf8 50))
                              (fitness-level uint)
                              (activities (list 5 (string-ascii 20)))
                              (availability (list 7 uint))
                              (location (string-utf8 100))
                              (goals (string-utf8 200)))
  (let (
    (caller tx-sender)
    (current-profile (unwrap! (get-profile caller) ERR-PROFILE-NOT-FOUND))
  )
    (asserts! (and (> (len name) u0)
                   (> fitness-level u0)
                   (<= fitness-level u5)) ERR-INVALID-PARAMETERS)

    (map-set user-profiles
      { user: caller }
      (merge current-profile {
        name: name,
        fitness-level: fitness-level,
        preferred-activities: activities,
        availability: availability,
        location: location,
        goals: goals
      })
    )

    (ok true)
  )
)

(define-public (set-match-preferences (min-fitness uint)
                                     (max-fitness uint)
                                     (partner-count uint)
                                     (max-distance uint)
                                     (activity-types (list 5 (string-ascii 20))))
  (let (
    (caller tx-sender)
  )
    (asserts! (is-some (get-profile caller)) ERR-PROFILE-NOT-FOUND)
    (asserts! (and (<= min-fitness max-fitness)
                   (<= min-fitness u5)
                   (<= max-fitness u5)
                   (> partner-count u0)) ERR-INVALID-PARAMETERS)

    (map-set match-preferences
      { user: caller }
      {
        min-fitness-level: min-fitness,
        max-fitness-level: max-fitness,
        preferred-partner-count: partner-count,
        max-distance: max-distance,
        activity-types: activity-types
      }
    )

    (ok true)
  )
)

(define-public (send-buddy-request (target principal) (message (string-utf8 200)))
  (let (
    (caller tx-sender)
    (current-height stacks-block-height)
  )
    (asserts! (not (is-eq caller target)) ERR-INVALID-PARAMETERS)
    (asserts! (is-some (get-profile caller)) ERR-PROFILE-NOT-FOUND)
    (asserts! (is-some (get-profile target)) ERR-PROFILE-NOT-FOUND)
    (asserts! (is-none (get-buddy-connection caller target)) ERR-INVALID-PARAMETERS)

    (map-set buddy-connections
      { requester: caller, target: target }
      {
        status: "pending",
        created-at: current-height,
        message: message
      }
    )

    (ok true)
  )
)

(define-public (respond-to-buddy-request (requester principal) (accept bool))
  (let (
    (caller tx-sender)
    (connection (unwrap! (get-buddy-connection requester caller) ERR-PROFILE-NOT-FOUND))
  )
    (asserts! (is-eq (get status connection) "pending") ERR-INVALID-PARAMETERS)

    (map-set buddy-connections
      { requester: requester, target: caller }
      (merge connection {
        status: (if accept "accepted" "declined")
      })
    )

    ;; If accepted, update both users' partner counts
    (if accept
        (begin
          (update-user-partner-count requester)
          (update-user-partner-count caller)
          (ok true))
        (ok true))
  )
)

;; Helper function to update partner count
(define-private (update-user-partner-count (user principal))
  (let (
    (current-stats (default-to
                     { total-workouts: u0, total-partners: u0, average-rating: u75, last-active: u0 }
                     (get-user-stats user)))
  )
    (map-set user-stats
      { user: user }
      (merge current-stats {
        total-partners: (+ (get total-partners current-stats) u1),
        last-active: stacks-block-height
      })
    )
  )
)

;; ==========================================================================
;; CONTRACT 2: WORKOUT SCHEDULING & PROGRESS TRACKING
;; ==========================================================================

;; Workout session structure
(define-map workout-sessions
  { session-id: uint }
  {
    creator: principal,
    participants: (list 10 principal),
    activity-type: (string-ascii 20),
    scheduled-time: uint,  ;; Block height
    duration-minutes: uint,
    location: (string-utf8 100),
    difficulty: uint,  ;; 1-5 scale
    max-participants: uint,
    status: (string-ascii 15),  ;; "scheduled", "active", "completed", "cancelled"
    created-at: uint
  }
)

;; Session participation tracking
(define-map session-participation
  { session-id: uint, user: principal }
  {
    status: (string-ascii 10),  ;; "joined", "completed", "no-show"
    joined-at: uint,
    completion-rating: uint,  ;; Out of 100, set after workout
    notes: (string-utf8 200)
  }
)

;; User progress tracking
(define-map user-progress
  { user: principal, week: uint }
  {
    workouts-completed: uint,
    total-duration: uint,  ;; In minutes
    activities: (list 10 (string-ascii 20)),
    goals-met: uint,
    goals-total: uint,
    week-start: uint  ;; Block height of week start
  }
)

;; Achievement system
(define-map user-achievements
  { user: principal }
  {
    achievements: (list 20 (string-ascii 30)),
    total-points: uint,
    current-streak: uint,
    longest-streak: uint,
    last-workout: uint
  }
)

;; Global counters
(define-data-var next-session-id uint u1)

;; Read-only functions

(define-read-only (get-workout-session (session-id uint))
  (map-get? workout-sessions { session-id: session-id })
)

(define-read-only (get-session-participation (session-id uint) (user principal))
  (map-get? session-participation { session-id: session-id, user: user })
)

(define-read-only (get-user-progress (user principal) (week uint))
  (map-get? user-progress { user: user, week: week })
)

(define-read-only (get-user-achievements (user principal))
  (map-get? user-achievements { user: user })
)

(define-read-only (get-current-week)
  ;; Simplified week calculation - in production would use more sophisticated logic
  (/ stacks-block-height u1008)  ;; Assuming ~1008 blocks per week
)

(define-read-only (is-session-full (session-id uint))
  (match (get-workout-session session-id)
    session (>= (len (get participants session)) (get max-participants session))
    true
  )
)

(define-read-only (can-join-session (session-id uint) (user principal))
  (match (get-workout-session session-id)
    session (and
              (not (is-session-full session-id))
              (is-eq (get status session) "scheduled")
              (> (get scheduled-time session) stacks-block-height)
              (is-none (get-session-participation session-id user)))
    false
  )
)

;; Public functions

(define-public (create-workout-session (activity-type (string-ascii 20))
                                      (scheduled-time uint)
                                      (duration-minutes uint)
                                      (location (string-utf8 100))
                                      (difficulty uint)
                                      (max-participants uint))
  (let (
    (caller tx-sender)
    (session-id (var-get next-session-id))
    (current-height stacks-block-height)
  )
    (asserts! (is-some (get-profile caller)) ERR-PROFILE-NOT-FOUND)
    (asserts! (and (> scheduled-time current-height)
                   (> duration-minutes u0)
                   (<= difficulty u5)
                   (> max-participants u0)
                   (<= max-participants u10)) ERR-INVALID-PARAMETERS)

    (map-set workout-sessions
      { session-id: session-id }
      {
        creator: caller,
        participants: (list caller),
        activity-type: activity-type,
        scheduled-time: scheduled-time,
        duration-minutes: duration-minutes,
        location: location,
        difficulty: difficulty,
        max-participants: max-participants,
        status: "scheduled",
        created-at: current-height
      }
    )

    (map-set session-participation
      { session-id: session-id, user: caller }
      {
        status: "joined",
        joined-at: current-height,
        completion-rating: u0,
        notes: u""
      }
    )

    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

(define-public (join-workout-session (session-id uint))
  (let (
    (caller tx-sender)
    (session (unwrap! (get-workout-session session-id) ERR-PROFILE-NOT-FOUND))
    (current-height stacks-block-height)
  )
    (asserts! (can-join-session session-id caller) ERR-INVALID-PARAMETERS)

    ;; Add participant to session
    (map-set workout-sessions
      { session-id: session-id }
      (merge session {
        participants: (unwrap! (as-max-len? (append (get participants session) caller) u10)
                              ERR-INVALID-PARAMETERS)
      })
    )

    ;; Record participation
    (map-set session-participation
      { session-id: session-id, user: caller }
      {
        status: "joined",
        joined-at: current-height,
        completion-rating: u0,
        notes: u""
      }
    )

    (ok true)
  )
)

(define-public (complete-workout-session (session-id uint) (rating uint) (notes (string-utf8 200)))
  (let (
    (caller tx-sender)
    (session (unwrap! (get-workout-session session-id) ERR-PROFILE-NOT-FOUND))
    (participation (unwrap! (get-session-participation session-id caller) ERR-PROFILE-NOT-FOUND))
  )
    (asserts! (is-eq (get status participation) "joined") ERR-INVALID-PARAMETERS)
    (asserts! (<= rating u100) ERR-INVALID-PARAMETERS)
    (asserts! (>= stacks-block-height (get scheduled-time session)) ERR-INVALID-PARAMETERS)

    ;; Update participation status
    (map-set session-participation
      { session-id: session-id, user: caller }
      (merge participation {
        status: "completed",
        completion-rating: rating,
        notes: notes
      })
    )

    ;; Update user progress
    (update-user-progress caller (get activity-type session) (get duration-minutes session))

    ;; Update achievements
    (update-user-achievements caller)

    (ok true)
  )
)

(define-public (cancel-workout-session (session-id uint))
  (let (
    (caller tx-sender)
    (session (unwrap! (get-workout-session session-id) ERR-PROFILE-NOT-FOUND))
  )
    (asserts! (is-eq caller (get creator session)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session) "scheduled") ERR-INVALID-PARAMETERS)

    (map-set workout-sessions
      { session-id: session-id }
      (merge session { status: "cancelled" })
    )

    (ok true)
  )
)

;; Helper functions for progress tracking

(define-private (update-user-progress (user principal) (activity (string-ascii 20)) (duration uint))
  (let (
    (current-week (get-current-week))
    (existing-progress (get-user-progress user current-week))
  )
    (match existing-progress
      progress (begin
                 (map-set user-progress
                   { user: user, week: current-week }
                   (merge progress {
                     workouts-completed: (+ (get workouts-completed progress) u1),
                     total-duration: (+ (get total-duration progress) duration),
                     activities: (default-to (get activities progress)
                                           (as-max-len?
                                             (append (get activities progress) activity) u10))
                   }))
                 true)
      (begin
        (map-set user-progress
          { user: user, week: current-week }
          {
            workouts-completed: u1,
            total-duration: duration,
            activities: (list activity),
            goals-met: u0,
            goals-total: u1,
            week-start: stacks-block-height
          })
        true)
    )
  )
)

(define-private (update-user-achievements (user principal))
  (let (
    (current-achievements (default-to
                            { achievements: (list), total-points: u0, current-streak: u0,
                              longest-streak: u0, last-workout: u0 }
                            (get-user-achievements user)))
    (new-streak (+ (get current-streak current-achievements) u1))
    (new-points (+ (get total-points current-achievements) u10))
  )
    (map-set user-achievements
      { user: user }
      (merge current-achievements {
        current-streak: new-streak,
        longest-streak: (max new-streak (get longest-streak current-achievements)),
        total-points: new-points,
        last-workout: stacks-block-height
      })
    )
  )
)

;; Admin functions (for contract owner only)

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)
