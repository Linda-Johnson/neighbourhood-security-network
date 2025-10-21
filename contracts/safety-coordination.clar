;; Safety Coordination Contract
;; Manages neighbour communication, safety alerts, incident reporting, and conflict mediation

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_INPUT (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))

;; Alert severity levels
(define-constant ALERT_LOW u1)
(define-constant ALERT_MEDIUM u2)
(define-constant ALERT_HIGH u3)
(define-constant ALERT_CRITICAL u4)

;; Incident status types
(define-constant STATUS_REPORTED u1)
(define-constant STATUS_INVESTIGATING u2)
(define-constant STATUS_MEDIATION u3)
(define-constant STATUS_RESOLVED u4)

;; Data Variables
(define-data-var next-neighbour-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var next-incident-id uint u1)
(define-data-var next-mediation-id uint u1)
(define-data-var registration-fee uint u1000000) ;; 1 STX in microSTX

;; Data Maps
(define-map neighbours uint {
  address: principal,
  name: (string-ascii 50),
  contact-info: (string-ascii 100),
  verified: bool,
  registration-block: uint,
  reputation-score: uint
})

(define-map neighbour-addresses principal uint)

(define-map safety-alerts uint {
  creator: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  severity: uint,
  location: (string-ascii 100),
  timestamp: uint,
  active: bool,
  response-count: uint
})

(define-map alert-responses { alert-id: uint, responder: principal } {
  response: (string-ascii 300),
  timestamp: uint
})

(define-map incidents uint {
  reporter: principal,
  title: (string-ascii 100),
  description: (string-ascii 1000),
  location: (string-ascii 100),
  timestamp: uint,
  status: uint,
  assigned-mediator: (optional principal),
  resolution-notes: (optional (string-ascii 500))
})

(define-map mediations uint {
  incident-id: uint,
  mediator: principal,
  parties: (list 10 principal),
  status: uint,
  start-time: uint,
  resolution-summary: (optional (string-ascii 500)),
  agreement-reached: bool
})

(define-map education-programs uint {
  organizer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  scheduled-time: uint,
  location: (string-ascii 100),
  max-participants: uint,
  current-participants: uint,
  active: bool
})

(define-map program-participants { program-id: uint, participant: principal } {
  registered-time: uint,
  attended: bool
})

;; Private Functions
(define-private (is-registered (user principal))
  (is-some (map-get? neighbour-addresses user))
)

(define-private (get-neighbour-id (user principal))
  (map-get? neighbour-addresses user)
)

(define-private (is-valid-severity (severity uint))
  (and (>= severity ALERT_LOW) (<= severity ALERT_CRITICAL))
)

(define-private (update-reputation (user principal) (points int))
  (match (get-neighbour-id user)
    neighbour-id
      (match (map-get? neighbours neighbour-id)
        neighbour-info
          (let ((current-score (get reputation-score neighbour-info))
                (new-score (if (> points 0)
                             (+ current-score (to-uint points))
                             (if (> current-score (to-uint (- 0 points)))
                               (- current-score (to-uint (- 0 points)))
                               u0))))
            (map-set neighbours neighbour-id
              (merge neighbour-info { reputation-score: new-score }))
            (ok new-score))
        ERR_NOT_FOUND)
    ERR_NOT_FOUND)
)

;; Public Functions
(define-public (register-neighbour (name (string-ascii 50)) (contact-info (string-ascii 100)))
  (let ((caller tx-sender)
        (neighbour-id (var-get next-neighbour-id)))
    (asserts! (not (is-registered caller)) ERR_ALREADY_EXISTS)
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (>= (stx-get-balance caller) (var-get registration-fee)) ERR_INSUFFICIENT_BALANCE)
    
    ;; Transfer registration fee to contract
    (try! (stx-transfer? (var-get registration-fee) caller (as-contract tx-sender)))
    
    ;; Register the neighbour
    (map-set neighbours neighbour-id {
      address: caller,
      name: name,
      contact-info: contact-info,
      verified: false,
      registration-block: burn-block-height,
      reputation-score: u100
    })
    
    (map-set neighbour-addresses caller neighbour-id)
    (var-set next-neighbour-id (+ neighbour-id u1))
    
    (ok neighbour-id)
  )
)

(define-public (verify-neighbour (neighbour-id uint))
  (let ((caller tx-sender))
    (asserts! (is-eq caller CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? neighbours neighbour-id)
      neighbour-info
        (begin
          (map-set neighbours neighbour-id
            (merge neighbour-info { verified: true }))
          (try! (update-reputation (get address neighbour-info) 50))
          (ok true))
      ERR_NOT_FOUND)
  )
)

(define-public (broadcast-safety-alert (title (string-ascii 100)) 
                                      (description (string-ascii 500))
                                      (severity uint)
                                      (location (string-ascii 100)))
  (let ((caller tx-sender)
        (alert-id (var-get next-alert-id)))
    (asserts! (is-registered caller) ERR_UNAUTHORIZED)
    (asserts! (is-valid-severity severity) ERR_INVALID_INPUT)
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    
    (map-set safety-alerts alert-id {
      creator: caller,
      title: title,
      description: description,
      severity: severity,
      location: location,
      timestamp: burn-block-height,
      active: true,
      response-count: u0
    })
    
    (var-set next-alert-id (+ alert-id u1))
    (try! (update-reputation caller 10))
    
    (ok alert-id)
  )
)

(define-public (respond-to-alert (alert-id uint) (response (string-ascii 300)))
  (let ((caller tx-sender))
    (asserts! (is-registered caller) ERR_UNAUTHORIZED)
    (asserts! (> (len response) u0) ERR_INVALID_INPUT)
    
    (match (map-get? safety-alerts alert-id)
      alert-info
        (if (get active alert-info)
          (begin
            (map-set alert-responses { alert-id: alert-id, responder: caller } {
              response: response,
              timestamp: burn-block-height
            })
            
            (map-set safety-alerts alert-id
              (merge alert-info { response-count: (+ (get response-count alert-info) u1) }))
            
            (try! (update-reputation caller 5))
            (ok true))
          ERR_INVALID_INPUT)
      ERR_NOT_FOUND)
  )
)

(define-public (report-incident (title (string-ascii 100))
                               (description (string-ascii 1000))
                               (location (string-ascii 100)))
  (let ((caller tx-sender)
        (incident-id (var-get next-incident-id)))
    (asserts! (is-registered caller) ERR_UNAUTHORIZED)
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    
    (map-set incidents incident-id {
      reporter: caller,
      title: title,
      description: description,
      location: location,
      timestamp: burn-block-height,
      status: STATUS_REPORTED,
      assigned-mediator: none,
      resolution-notes: none
    })
    
    (var-set next-incident-id (+ incident-id u1))
    (try! (update-reputation caller 15))
    
    (ok incident-id)
  )
)

(define-public (assign-mediator (incident-id uint) (mediator principal))
  (let ((caller tx-sender))
    (asserts! (is-eq caller CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-registered mediator) ERR_NOT_FOUND)
    
    (match (map-get? incidents incident-id)
      incident-info
        (begin
          (map-set incidents incident-id
            (merge incident-info { 
              assigned-mediator: (some mediator),
              status: STATUS_INVESTIGATING
            }))
          (try! (update-reputation mediator 25))
          (ok true))
      ERR_NOT_FOUND)
  )
)

(define-public (start-mediation (incident-id uint) (parties (list 10 principal)))
  (let ((caller tx-sender)
        (mediation-id (var-get next-mediation-id)))
    (match (map-get? incidents incident-id)
      incident-info
        (if (is-some (get assigned-mediator incident-info))
          (begin
            (asserts! (is-eq caller (unwrap-panic (get assigned-mediator incident-info))) ERR_UNAUTHORIZED)
            
            (map-set mediations mediation-id {
              incident-id: incident-id,
              mediator: caller,
              parties: parties,
              status: STATUS_MEDIATION,
      start-time: burn-block-height,
              resolution-summary: none,
              agreement-reached: false
            })
            
            (map-set incidents incident-id
              (merge incident-info { status: STATUS_MEDIATION }))
            
            (var-set next-mediation-id (+ mediation-id u1))
            (ok mediation-id))
          ERR_UNAUTHORIZED)
      ERR_NOT_FOUND)
  )
)

(define-public (resolve-mediation (mediation-id uint) 
                                 (resolution-summary (string-ascii 500))
                                 (agreement-reached bool))
  (let ((caller tx-sender))
    (match (map-get? mediations mediation-id)
      mediation-info
        (begin
          (asserts! (is-eq caller (get mediator mediation-info)) ERR_UNAUTHORIZED)
          
          (map-set mediations mediation-id
            (merge mediation-info {
              resolution-summary: (some resolution-summary),
              agreement-reached: agreement-reached
            }))
          
          (match (map-get? incidents (get incident-id mediation-info))
            incident-info
              (map-set incidents (get incident-id mediation-info)
                (merge incident-info {
                  status: STATUS_RESOLVED,
                  resolution-notes: (some resolution-summary)
                }))
            false)
          
          (try! (update-reputation caller (if agreement-reached 50 25)))
          (ok true))
      ERR_NOT_FOUND)
  )
)

;; Read-only functions
(define-read-only (get-neighbour (neighbour-id uint))
  (map-get? neighbours neighbour-id)
)

(define-read-only (get-alert (alert-id uint))
  (map-get? safety-alerts alert-id)
)

(define-read-only (get-incident (incident-id uint))
  (map-get? incidents incident-id)
)

(define-read-only (get-mediation (mediation-id uint))
  (map-get? mediations mediation-id)
)

(define-read-only (get-alert-response (alert-id uint) (responder principal))
  (map-get? alert-responses { alert-id: alert-id, responder: responder })
)

(define-read-only (is-neighbour-registered (address principal))
  (is-registered address)
)

(define-read-only (get-registration-fee)
  (var-get registration-fee)
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

