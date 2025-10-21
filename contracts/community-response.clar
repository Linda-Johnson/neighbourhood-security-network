;; Community Response Contract
;; Manages response teams, emergency coordination, neighbourhood watch, and mental health support

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_INVALID_INPUT (err u202))
(define-constant ERR_ALREADY_EXISTS (err u203))
(define-constant ERR_TEAM_FULL (err u204))
(define-constant ERR_NOT_TEAM_MEMBER (err u205))

;; Response team types
(define-constant TEAM_EMERGENCY u1)
(define-constant TEAM_PATROL u2)
(define-constant TEAM_MEDIATION u3)
(define-constant TEAM_SUPPORT u4)

;; Emergency priority levels
(define-constant PRIORITY_LOW u1)
(define-constant PRIORITY_MEDIUM u2)
(define-constant PRIORITY_HIGH u3)
(define-constant PRIORITY_CRITICAL u4)

;; Watch patrol status
(define-constant PATROL_SCHEDULED u1)
(define-constant PATROL_ACTIVE u2)
(define-constant PATROL_COMPLETED u3)
(define-constant PATROL_CANCELLED u4)

;; Data Variables
(define-data-var next-team-id uint u1)
(define-data-var next-emergency-id uint u1)
(define-data-var next-patrol-id uint u1)
(define-data-var next-training-id uint u1)
(define-data-var min-team-size uint u3)
(define-data-var max-team-size uint u15)

;; Data Maps
(define-map response-teams uint {
  name: (string-ascii 100),
  team-type: uint,
  leader: principal,
  max-members: uint,
  current-members: uint,
  active: bool,
  created-block: uint,
  description: (string-ascii 300)
})

(define-map team-members { team-id: uint, member: principal } {
  joined-block: uint,
  role: (string-ascii 50),
  training-completed: bool,
  active: bool
})

(define-map emergency-situations uint {
  reporter: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  location: (string-ascii 100),
  priority: uint,
  timestamp: uint,
  assigned-team: (optional uint),
  status: uint,
  professional-services-contacted: bool,
  resolution-notes: (optional (string-ascii 500))
})

(define-map neighbourhood-patrols uint {
  team-id: uint,
  scheduled-time: uint,
  duration-hours: uint,
  patrol-area: (string-ascii 150),
  assigned-members: (list 10 principal),
  status: uint,
  start-time: (optional uint),
  end-time: (optional uint),
  incident-reports: (list 5 uint)
})

(define-map patrol-reports { patrol-id: uint, reporter: principal } {
  timestamp: uint,
  location: (string-ascii 100),
  description: (string-ascii 300),
  severity: uint,
  photo-hash: (optional (string-ascii 64))
})

(define-map mental-health-support uint {
  provider: principal,
  specialization: (string-ascii 100),
  availability-schedule: (string-ascii 200),
  contact-method: (string-ascii 100),
  verified: bool,
  sessions-completed: uint,
  rating-sum: uint,
  rating-count: uint
})

(define-map support-sessions { provider-id: uint, session-id: uint } {
  participant: principal,
  scheduled-time: uint,
  duration-minutes: uint,
  session-type: (string-ascii 50),
  completed: bool,
  feedback-rating: (optional uint)
})

(define-map training-programs uint {
  title: (string-ascii 100),
  description: (string-ascii 400),
  trainer: principal,
  scheduled-time: uint,
  duration-hours: uint,
  max-participants: uint,
  current-participants: uint,
  location: (string-ascii 100),
  training-type: (string-ascii 50),
  completed: bool
})

(define-map training-participants { program-id: uint, participant: principal } {
  registered-time: uint,
  attended: bool,
  certification-earned: bool
})

;; Private Functions
(define-private (is-team-member (team-id uint) (member principal))
  (match (map-get? team-members { team-id: team-id, member: member })
    member-info (get active member-info)
    false
  )
)

(define-private (is-team-leader (team-id uint) (potential-leader principal))
  (match (map-get? response-teams team-id)
    team-info (is-eq (get leader team-info) potential-leader)
    false
  )
)

(define-private (is-valid-priority (priority uint))
  (and (>= priority PRIORITY_LOW) (<= priority PRIORITY_CRITICAL))
)

(define-private (calculate-average-rating (sum uint) (count uint))
  (if (> count u0)
    (/ sum count)
    u0
  )
)

(define-private (update-team-member-count (team-id uint) (change int))
  (match (map-get? response-teams team-id)
    team-info
      (let ((current-count (get current-members team-info))
            (new-count (if (> change 0)
                         (+ current-count (to-uint change))
                         (if (> current-count (to-uint (- 0 change)))
                           (- current-count (to-uint (- 0 change)))
                           u0))))
        (map-set response-teams team-id
          (merge team-info { current-members: new-count }))
        (ok new-count))
    ERR_NOT_FOUND
  )
)

;; Public Functions
(define-public (create-response-team (name (string-ascii 100))
                                    (team-type uint)
                                    (max-members uint)
                                    (description (string-ascii 300)))
  (let ((caller tx-sender)
        (team-id (var-get next-team-id)))
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (and (>= team-type TEAM_EMERGENCY) (<= team-type TEAM_SUPPORT)) ERR_INVALID_INPUT)
    (asserts! (and (>= max-members (var-get min-team-size)) (<= max-members (var-get max-team-size))) ERR_INVALID_INPUT)
    
    (map-set response-teams team-id {
      name: name,
      team-type: team-type,
      leader: caller,
      max-members: max-members,
      current-members: u1,
      active: true,
      created-block: burn-block-height,
      description: description
    })
    
    ;; Add creator as team leader
    (map-set team-members { team-id: team-id, member: caller } {
      joined-block: burn-block-height,
      role: "Team Leader",
      training-completed: false,
      active: true
    })
    
    (var-set next-team-id (+ team-id u1))
    (ok team-id)
  )
)

(define-public (join-response-team (team-id uint) (role (string-ascii 50)))
  (let ((caller tx-sender))
    (match (map-get? response-teams team-id)
      team-info
        (begin
          (asserts! (get active team-info) ERR_INVALID_INPUT)
          (asserts! (< (get current-members team-info) (get max-members team-info)) ERR_TEAM_FULL)
          (asserts! (not (is-team-member team-id caller)) ERR_ALREADY_EXISTS)
          
          (map-set team-members { team-id: team-id, member: caller } {
            joined-block: burn-block-height,
            role: role,
            training-completed: false,
            active: true
          })
          
          (try! (update-team-member-count team-id 1))
          (ok true))
      ERR_NOT_FOUND)
  )
)

(define-public (report-emergency (title (string-ascii 100))
                                (description (string-ascii 500))
                                (location (string-ascii 100))
                                (priority uint))
  (let ((caller tx-sender)
        (emergency-id (var-get next-emergency-id)))
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (is-valid-priority priority) ERR_INVALID_INPUT)
    
    (map-set emergency-situations emergency-id {
      reporter: caller,
      title: title,
      description: description,
      location: location,
      priority: priority,
      timestamp: burn-block-height,
      assigned-team: none,
      status: u1,
      professional-services-contacted: false,
      resolution-notes: none
    })
    
    (var-set next-emergency-id (+ emergency-id u1))
    (ok emergency-id)
  )
)

(define-public (assign-emergency-team (emergency-id uint) (team-id uint))
  (let ((caller tx-sender))
    (asserts! (or (is-eq caller CONTRACT_OWNER) 
                  (is-team-leader team-id caller)) ERR_UNAUTHORIZED)
    
    (match (map-get? emergency-situations emergency-id)
      emergency-info
        (match (map-get? response-teams team-id)
          team-info
            (begin
              (asserts! (get active team-info) ERR_INVALID_INPUT)
              (map-set emergency-situations emergency-id
                (merge emergency-info { 
                  assigned-team: (some team-id),
                  status: u2
                }))
              (ok true))
          ERR_NOT_FOUND)
      ERR_NOT_FOUND)
  )
)

(define-public (schedule-patrol (team-id uint)
                               (scheduled-time uint)
                               (duration-hours uint)
                               (patrol-area (string-ascii 150))
                               (assigned-members (list 10 principal)))
  (let ((caller tx-sender)
        (patrol-id (var-get next-patrol-id)))
    (asserts! (is-team-leader team-id caller) ERR_UNAUTHORIZED)
    (asserts! (> duration-hours u0) ERR_INVALID_INPUT)
    (asserts! (> (len assigned-members) u0) ERR_INVALID_INPUT)
    
    (map-set neighbourhood-patrols patrol-id {
      team-id: team-id,
      scheduled-time: scheduled-time,
      duration-hours: duration-hours,
      patrol-area: patrol-area,
      assigned-members: assigned-members,
      status: PATROL_SCHEDULED,
      start-time: none,
      end-time: none,
      incident-reports: (list)
    })
    
    (var-set next-patrol-id (+ patrol-id u1))
    (ok patrol-id)
  )
)

(define-public (start-patrol (patrol-id uint))
  (let ((caller tx-sender))
    (match (map-get? neighbourhood-patrols patrol-id)
      patrol-info
        (begin
          (asserts! (is-some (index-of (get assigned-members patrol-info) caller)) ERR_NOT_TEAM_MEMBER)
          (asserts! (is-eq (get status patrol-info) PATROL_SCHEDULED) ERR_INVALID_INPUT)
          
          (map-set neighbourhood-patrols patrol-id
            (merge patrol-info {
              status: PATROL_ACTIVE,
              start-time: (some burn-block-height)
            }))
          (ok true))
      ERR_NOT_FOUND)
  )
)

(define-public (register-mental-health-provider (specialization (string-ascii 100))
                                               (availability-schedule (string-ascii 200))
                                               (contact-method (string-ascii 100)))
  (let ((caller tx-sender)
        (provider-id (var-get next-team-id)))
    (asserts! (> (len specialization) u0) ERR_INVALID_INPUT)
    
    (map-set mental-health-support provider-id {
      provider: caller,
      specialization: specialization,
      availability-schedule: availability-schedule,
      contact-method: contact-method,
      verified: false,
      sessions-completed: u0,
      rating-sum: u0,
      rating-count: u0
    })
    
    (ok provider-id)
  )
)

(define-public (create-training-program (title (string-ascii 100))
                                       (description (string-ascii 400))
                                       (scheduled-time uint)
                                       (duration-hours uint)
                                       (max-participants uint)
                                       (location (string-ascii 100))
                                       (training-type (string-ascii 50)))
  (let ((caller tx-sender)
        (training-id (var-get next-training-id)))
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (> duration-hours u0) ERR_INVALID_INPUT)
    (asserts! (> max-participants u0) ERR_INVALID_INPUT)
    
    (map-set training-programs training-id {
      title: title,
      description: description,
      trainer: caller,
      scheduled-time: scheduled-time,
      duration-hours: duration-hours,
      max-participants: max-participants,
      current-participants: u0,
      location: location,
      training-type: training-type,
      completed: false
    })
    
    (var-set next-training-id (+ training-id u1))
    (ok training-id)
  )
)

(define-public (enroll-in-training (training-id uint))
  (let ((caller tx-sender))
    (match (map-get? training-programs training-id)
      program-info
        (begin
          (asserts! (not (get completed program-info)) ERR_INVALID_INPUT)
          (asserts! (< (get current-participants program-info) (get max-participants program-info)) ERR_TEAM_FULL)
          
          (map-set training-participants { program-id: training-id, participant: caller } {
            registered-time: burn-block-height,
            attended: false,
            certification-earned: false
          })
          
          (map-set training-programs training-id
            (merge program-info { 
              current-participants: (+ (get current-participants program-info) u1)
            }))
          (ok true))
      ERR_NOT_FOUND)
  )
)

;; Read-only functions
(define-read-only (get-response-team (team-id uint))
  (map-get? response-teams team-id)
)

(define-read-only (get-team-member-info (team-id uint) (member principal))
  (map-get? team-members { team-id: team-id, member: member })
)

(define-read-only (get-emergency (emergency-id uint))
  (map-get? emergency-situations emergency-id)
)

(define-read-only (get-patrol (patrol-id uint))
  (map-get? neighbourhood-patrols patrol-id)
)

(define-read-only (get-mental-health-provider (provider-id uint))
  (map-get? mental-health-support provider-id)
)

(define-read-only (get-training-program (training-id uint))
  (map-get? training-programs training-id)
)

(define-read-only (is-member-of-team (team-id uint) (member principal))
  (is-team-member team-id member)
)

(define-read-only (get-team-settings)
  {
    min-team-size: (var-get min-team-size),
    max-team-size: (var-get max-team-size)
  }
)

