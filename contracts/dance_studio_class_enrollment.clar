;; title: dance_studio_class_enrollment
;; version: 1.0.0
;; summary: Smart contract for Dance Studio Class Enrollment

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-CLASS-FULL u409)
(define-constant ERR-ALREADY-ENROLLED u400)
(define-constant ERR-INVALID-CLASS u422)

(define-data-var studio-owner principal tx-sender)
(define-data-var next-class-id uint u0)

(define-map classes
  { class-id: uint }
  { instructor: principal, name: (string-ascii 50), max-capacity: uint, enrolled-count: uint, class-level: (string-ascii 20), created-at: uint }
)

(define-map enrollments
  { student: principal, class-id: uint }
  { enrolled-at: uint, attended: bool }
)

(define-map class-roster
  { class-id: uint, student-index: uint }
  { student: principal }
)

(define-read-only (get-class (class-id uint))
  (map-get? classes { class-id: class-id })
)

(define-read-only (is-enrolled (student principal) (class-id uint))
  (is-some (map-get? enrollments { student: student, class-id: class-id }))
)

(define-read-only (get-class-available-spots (class-id uint))
  (match (map-get? classes { class-id: class-id })
    class-data (- (get max-capacity class-data) (get enrolled-count class-data))
    u0
  )
)

(define-public (create-class (name (string-ascii 50)) (max-capacity uint) (level (string-ascii 20)))
  (if (is-eq tx-sender (var-get studio-owner))
    (let ((new-class-id (var-get next-class-id)))
      (map-set classes
        { class-id: new-class-id }
        { instructor: tx-sender, name: name, max-capacity: max-capacity, enrolled-count: u0, class-level: level, created-at: burn-block-height }
      )
      (var-set next-class-id (+ new-class-id u1))
      (ok new-class-id)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (enroll-student (student principal) (class-id uint))
  (match (map-get? classes { class-id: class-id })
    class-data (if (is-some (map-get? enrollments { student: student, class-id: class-id }))
      (err ERR-ALREADY-ENROLLED)
      (if (>= (get enrolled-count class-data) (get max-capacity class-data))
        (err ERR-CLASS-FULL)
        (begin
          (map-set classes
            { class-id: class-id }
            (merge class-data { enrolled-count: (+ (get enrolled-count class-data) u1) })
          )
          (map-set enrollments
            { student: student, class-id: class-id }
            { enrolled-at: burn-block-height, attended: false }
          )
          (ok true)
        )
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (unenroll-student (student principal) (class-id uint))
  (match (map-get? enrollments { student: student, class-id: class-id })
    enrollment-data (match (map-get? classes { class-id: class-id })
      class-data (begin
        (map-set classes
          { class-id: class-id }
          (merge class-data { enrolled-count: (- (get enrolled-count class-data) u1) })
        )
        (map-delete enrollments { student: student, class-id: class-id })
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (mark-attendance (student principal) (class-id uint))
  (if (is-eq tx-sender (var-get studio-owner))
    (match (map-get? enrollments { student: student, class-id: class-id })
      enrollment-data (begin
        (map-set enrollments
          { student: student, class-id: class-id }
          (merge enrollment-data { attended: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)
