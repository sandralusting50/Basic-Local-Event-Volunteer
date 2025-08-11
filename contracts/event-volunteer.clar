;; volunteer-system.clar
;; Basic Local Event Volunteer Management System

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-HOURS (err u103))

(define-data-var contract-owner principal tx-sender)

;; Events
(define-map events
  uint
  {
    name: (string-ascii 100),
    date: uint,
    creator: principal,
    active: bool
  }
)

(define-data-var next-event-id uint u1)

;; Volunteer roles for events
(define-map event-roles
  {event-id: uint, role: (string-ascii 50)}
  {
    required-skill: (optional (string-ascii 50)),
    max-volunteers: uint,
    current-count: uint
  }
)

;; Volunteer signups
(define-map volunteer-assignments
  {event-id: uint, volunteer: principal}
  {
    role: (string-ascii 50),
    signup-block: uint,
    hours-committed: uint,
    hours-completed: uint
  }
)

;; Volunteer skills
(define-map volunteer-skills
  principal
  (list 10 (string-ascii 50))
)

;; Create new event
(define-public (create-event (name (string-ascii 100)) (date uint))
  (let ((event-id (var-get next-event-id)))
    (map-set events event-id {
      name: name,
      date: date,
      creator: tx-sender,
      active: true
    })
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

;; Add role to event
(define-public (add-event-role
  (event-id uint)
  (role (string-ascii 50))
  (required-skill (optional (string-ascii 50)))
  (max-volunteers uint)
)
  (let ((event (unwrap! (map-get? events event-id) ERR-NOT-FOUND)))
    (asserts! (is-eq (get creator event) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? event-roles {event-id: event-id, role: role})) ERR-ALREADY-EXISTS)
    (map-set event-roles
      {event-id: event-id, role: role}
      {
        required-skill: required-skill,
        max-volunteers: max-volunteers,
        current-count: u0
      }
    )
    (ok true)
  )
)

;; Volunteer signup for role
(define-public (signup-volunteer (event-id uint) (role (string-ascii 50)) (hours-committed uint))
  (let (
    (event (unwrap! (map-get? events event-id) ERR-NOT-FOUND))
    (role-info (unwrap! (map-get? event-roles {event-id: event-id, role: role}) ERR-NOT-FOUND))
    (volunteer-skills-list (default-to (list) (map-get? volunteer-skills tx-sender)))
  )
    (asserts! (get active event) ERR-UNAUTHORIZED)
    (asserts! (< (get current-count role-info) (get max-volunteers role-info)) ERR-UNAUTHORIZED)
    (asserts! (> hours-committed u0) ERR-INVALID-HOURS)
    (asserts! (is-none (map-get? volunteer-assignments {event-id: event-id, volunteer: tx-sender})) ERR-ALREADY-EXISTS)

    ;; Check skill requirement if exists
    (match (get required-skill role-info)
      required-skill (asserts! (is-some (index-of volunteer-skills-list required-skill)) ERR-UNAUTHORIZED)
      true
    )

    ;; Record assignment
    (map-set volunteer-assignments
      {event-id: event-id, volunteer: tx-sender}
      {
        role: role,
        signup-block: stacks-block-height,
        hours-committed: hours-committed,
        hours-completed: u0
      }
    )

    ;; Update role count
    (map-set event-roles
      {event-id: event-id, role: role}
      (merge role-info {current-count: (+ (get current-count role-info) u1)})
    )

    (ok true)
  )
)

;; Add volunteer skills
(define-public (add-volunteer-skills (skills (list 10 (string-ascii 50))))
  (begin
    (map-set volunteer-skills tx-sender skills)
    (ok true)
  )
)

;; Log completed hours (event creator only)
(define-public (log-volunteer-hours (event-id uint) (volunteer principal) (hours-completed uint))
  (let (
    (event (unwrap! (map-get? events event-id) ERR-NOT-FOUND))
    (assignment (unwrap! (map-get? volunteer-assignments {event-id: event-id, volunteer: volunteer}) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get creator event) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= hours-completed (get hours-committed assignment)) ERR-INVALID-HOURS)

    (map-set volunteer-assignments
      {event-id: event-id, volunteer: volunteer}
      (merge assignment {hours-completed: hours-completed})
    )

    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-event (event-id uint))
  (map-get? events event-id)
)

(define-read-only (get-event-role (event-id uint) (role (string-ascii 50)))
  (map-get? event-roles {event-id: event-id, role: role})
)

(define-read-only (get-volunteer-assignment (event-id uint) (volunteer principal))
  (map-get? volunteer-assignments {event-id: event-id, volunteer: volunteer})
)

(define-read-only (get-volunteer-skills (volunteer principal))
  (map-get? volunteer-skills volunteer)
)

(define-read-only (get-total-volunteer-hours (volunteer principal))
  u0 ;; Simplified - would require iteration over all volunteer assignments
)
