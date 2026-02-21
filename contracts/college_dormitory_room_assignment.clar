;; title: college_dormitory_room_assignment
;; version: 1.0.0
;; summary: Smart contract for College Dormitory Room Assignment

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ROOM-OCCUPIED u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-NO-AVAILABILITY u503)

(define-constant CONTRACT-OWNER tx-sender)
(define-data-var total-rooms uint u0)

(define-map rooms
  { room-id: uint }
  { room-number: (string-ascii 10), capacity: uint, occupied: bool, assigned-to: (optional principal), assignment-date: uint }
)

(define-map student-assignments
  { student: principal }
  { room-id: uint, assignment-date: uint, status: (string-ascii 20) }
)

(define-map room-preferences
  { student: principal }
  { preferred-room-type: (string-ascii 20), floor-preference: uint }
)

(define-read-only (get-room-info (room-id uint))
  (ok (map-get? rooms { room-id: room-id }))
)

(define-read-only (get-student-assignment (student principal))
  (ok (map-get? student-assignments { student: student }))
)

(define-read-only (get-available-rooms)
  (ok (var-get total-rooms))
)

(define-public (create-room (room-id uint) (room-number (string-ascii 10)) (capacity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (> capacity u0) (err ERR-INVALID-INPUT))
    (map-set rooms
      { room-id: room-id }
      { room-number: room-number, capacity: capacity, occupied: false, assigned-to: none, assignment-date: burn-block-height }
    )
    (var-set total-rooms (+ (var-get total-rooms) u1))
    (ok room-id)
  )
)

(define-public (assign-room (student principal) (room-id uint))
  (let (
    (room (map-get? rooms { room-id: room-id }))
    (existing-assignment (map-get? student-assignments { student: student }))
  )
    (asserts! (is-some room) (err ERR-NOT-FOUND))
    (asserts! (is-none existing-assignment) (err ERR-ROOM-OCCUPIED))
    (let ((room-data (unwrap! room (err ERR-NOT-FOUND))))
      (asserts! (not (get occupied room-data)) (err ERR-ROOM-OCCUPIED))
      (map-set rooms
        { room-id: room-id }
        { room-number: (get room-number room-data), capacity: (get capacity room-data), occupied: true, assigned-to: (some student), assignment-date: burn-block-height }
      )
      (map-set student-assignments
        { student: student }
        { room-id: room-id, assignment-date: burn-block-height, status: "assigned" }
      )
      (ok room-id)
    )
  )
)

(define-public (unassign-room (student principal))
  (let (
    (assignment (map-get? student-assignments { student: student }))
  )
    (asserts! (is-some assignment) (err ERR-NOT-FOUND))
    (let ((assign-data (unwrap! assignment (err ERR-NOT-FOUND))))
      (let ((room-id (get room-id assign-data)))
        (let ((room (unwrap! (map-get? rooms { room-id: room-id }) (err ERR-NOT-FOUND))))
          (map-set rooms
            { room-id: room-id }
            { room-number: (get room-number room), capacity: (get capacity room), occupied: false, assigned-to: none, assignment-date: burn-block-height }
          )
          (map-delete student-assignments { student: student })
          (ok true)
        )
      )
    )
  )
)

(define-public (set-room-preference (student principal) (room-type (string-ascii 20)) (floor uint))
  (begin
    (map-set room-preferences
      { student: student }
      { preferred-room-type: room-type, floor-preference: floor }
    )
    (ok true)
  )
)
