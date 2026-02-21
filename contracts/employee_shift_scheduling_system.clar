;; title: employee_shift_scheduling_system
;; version: 1.0.0
;; summary: Smart contract for Employee Shift Scheduling System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-SHIFT u400)
(define-constant ERR-CONFLICT u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-shift-id uint u1)
(define-data-var next-employee-id uint u1)

(define-map employees
  { employee-id: uint }
  { name: (string-ascii 64), department: (string-ascii 32), active: bool }
)

(define-map shifts
  { shift-id: uint }
  { employee-id: uint, start-block: uint, end-block: uint, shift-type: (string-ascii 16), status: (string-ascii 16) }
)

(define-map shift-requests
  { request-id: uint }
  { employee-id: uint, shift-id: uint, request-type: (string-ascii 16), timestamp: uint }
)

(define-map employee-hours
  { employee-id: uint }
  { total-hours: uint, shifts-completed: uint }
)

(define-public (register-employee (name (string-ascii 64)) (department (string-ascii 32)))
  (let ((emp-id (var-get next-employee-id)))
    (map-set employees
      { employee-id: emp-id }
      { name: name, department: department, active: true }
    )
    (var-set next-employee-id (+ emp-id u1))
    (ok emp-id)
  )
)

(define-public (create-shift (employee-id uint) (start-block uint) (end-block uint) (shift-type (string-ascii 16)))
  (let ((shift-id (var-get next-shift-id)))
    (if (> end-block start-block)
      (begin
        (map-set shifts
          { shift-id: shift-id }
          { employee-id: employee-id, start-block: start-block, end-block: end-block, shift-type: shift-type, status: "scheduled" }
        )
        (var-set next-shift-id (+ shift-id u1))
        (ok shift-id)
      )
      (err ERR-INVALID-SHIFT)
    )
  )
)

(define-public (complete-shift (shift-id uint))
  (let ((shift (map-get? shifts { shift-id: shift-id })))
    (if (is-some shift)
      (let ((shift-data (unwrap! shift (err ERR-NOT-FOUND)))
            (emp-id (get employee-id (unwrap! shift (err ERR-NOT-FOUND))))
            (hours (- (get end-block (unwrap! shift (err ERR-NOT-FOUND))) (get start-block (unwrap! shift (err ERR-NOT-FOUND))))))
        (map-set shifts
          { shift-id: shift-id }
          (merge shift-data { status: "completed" })
        )
        (let ((current-hours (map-get? employee-hours { employee-id: emp-id })))
          (if (is-some current-hours)
            (let ((hours-data (unwrap! current-hours (err ERR-NOT-FOUND))))
              (map-set employee-hours
                { employee-id: emp-id }
                { total-hours: (+ (get total-hours hours-data) hours), shifts-completed: (+ (get shifts-completed hours-data) u1) }
              )
              (ok true)
            )
            (begin
              (map-set employee-hours
                { employee-id: emp-id }
                { total-hours: hours, shifts-completed: u1 }
              )
              (ok true)
            )
          )
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (swap-shift-request (employee-id uint) (shift-id uint) (request-type (string-ascii 16)))
  (let ((req-id (var-get next-shift-id)))
    (map-set shift-requests
      { request-id: req-id }
      { employee-id: employee-id, shift-id: shift-id, request-type: request-type, timestamp: block-height }
    )
    (var-set next-shift-id (+ req-id u1))
    (ok req-id)
  )
)

(define-public (cancel-shift (shift-id uint))
  (let ((shift (map-get? shifts { shift-id: shift-id })))
    (if (is-some shift)
      (let ((shift-data (unwrap! shift (err ERR-NOT-FOUND))))
        (map-set shifts
          { shift-id: shift-id }
          (merge shift-data { status: "cancelled" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-employee-info (employee-id uint))
  (map-get? employees { employee-id: employee-id })
)

(define-read-only (get-shift-details (shift-id uint))
  (map-get? shifts { shift-id: shift-id })
)

(define-read-only (get-employee-hours (employee-id uint))
  (map-get? employee-hours { employee-id: employee-id })
)
