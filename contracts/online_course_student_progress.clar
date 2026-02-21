;; title: online_course_student_progress
;; version: 1.0.0
;; summary: Smart contract for Online Course Student Progress

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-PROGRESS (err u400))
(define-constant ERR-COURSE-NOT-FOUND (err u402))
(define-constant ERR-ALREADY-ENROLLED (err u403))
(define-constant ERR-NOT-ENROLLED (err u405))

(define-data-var course-counter uint u0)
(define-data-var student-counter uint u0)

(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 256),
    instructor: principal,
    total-modules: uint,
    created-at: uint,
    description: (string-ascii 512)
  }
)

(define-map student-enrollments
  { student: principal, course-id: uint }
  {
    enrolled-at: uint,
    completed-modules: uint,
    progress-percentage: uint,
    is-completed: bool,
    last-accessed: uint
  }
)

(define-map module-progress
  { student: principal, course-id: uint, module-id: uint }
  {
    completed-at: uint,
    quiz-score: uint,
    is-passed: bool
  }
)

(define-map student-profile
  { student: principal }
  {
    name: (string-ascii 128),
    email: (string-ascii 128),
    total-courses-enrolled: uint,
    total-courses-completed: uint,
    joined-at: uint
  }
)

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-student-enrollment (student principal) (course-id uint))
  (map-get? student-enrollments { student: student, course-id: course-id })
)

(define-read-only (get-module-progress (student principal) (course-id uint) (module-id uint))
  (map-get? module-progress { student: student, course-id: course-id, module-id: module-id })
)

(define-read-only (get-student-profile (student principal))
  (map-get? student-profile { student: student })
)

(define-read-only (get-course-counter)
  (ok (var-get course-counter))
)

(define-public (create-course (title (string-ascii 256)) (description (string-ascii 512)) (total-modules uint))
  (let ((course-id (var-get course-counter)))
    (if (is-eq tx-sender contract-owner)
      (begin
        (map-set courses
          { course-id: course-id }
          {
            title: title,
            instructor: tx-sender,
            total-modules: total-modules,
            created-at: burn-block-height,
            description: description
          }
        )
        (var-set course-counter (+ course-id u1))
        (ok course-id)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (enroll-in-course (course-id uint) (student-name (string-ascii 128)) (student-email (string-ascii 128)))
  (let ((course (map-get? courses { course-id: course-id })))
    (match course
      course-data
      (if (is-none (map-get? student-enrollments { student: tx-sender, course-id: course-id }))
        (begin
          (map-set student-enrollments
            { student: tx-sender, course-id: course-id }
            {
              enrolled-at: burn-block-height,
              completed-modules: u0,
              progress-percentage: u0,
              is-completed: false,
              last-accessed: burn-block-height
            }
          )
          (if (is-none (map-get? student-profile { student: tx-sender }))
            (map-set student-profile
              { student: tx-sender }
              {
                name: student-name,
                email: student-email,
                total-courses-enrolled: u1,
                total-courses-completed: u0,
                joined-at: burn-block-height
              }
            )
            (let ((profile (unwrap! (map-get? student-profile { student: tx-sender }) ERR-NOT-FOUND)))
              (map-set student-profile
                { student: tx-sender }
                {
                  name: (get name profile),
                  email: (get email profile),
                  total-courses-enrolled: (+ (get total-courses-enrolled profile) u1),
                  total-courses-completed: (get total-courses-completed profile),
                  joined-at: (get joined-at profile)
                }
              )
            )
          )
          (ok true)
        )
        ERR-ALREADY-ENROLLED
      )
      ERR-COURSE-NOT-FOUND
    )
  )
)

(define-public (complete-module (course-id uint) (module-id uint) (quiz-score uint))
  (let (
    (enrollment (map-get? student-enrollments { student: tx-sender, course-id: course-id }))
    (course (map-get? courses { course-id: course-id }))
  )
    (match enrollment
      enrollment-data
      (match course
        course-data
        (if (and (>= quiz-score u60) (<= module-id (get total-modules course-data)))
          (let (
            (new-completed (+ (get completed-modules enrollment-data) u1))
            (new-progress (/ (* new-completed u100) (get total-modules course-data)))
            (is-course-completed (is-eq new-completed (get total-modules course-data)))
          )
            (map-set module-progress
              { student: tx-sender, course-id: course-id, module-id: module-id }
              {
                completed-at: burn-block-height,
                quiz-score: quiz-score,
                is-passed: true
              }
            )
            (map-set student-enrollments
              { student: tx-sender, course-id: course-id }
              {
                enrolled-at: (get enrolled-at enrollment-data),
                completed-modules: new-completed,
                progress-percentage: new-progress,
                is-completed: is-course-completed,
                last-accessed: burn-block-height
              }
            )
            (if is-course-completed
              (let ((profile (unwrap! (map-get? student-profile { student: tx-sender }) ERR-NOT-FOUND)))
                (map-set student-profile
                  { student: tx-sender }
                  {
                    name: (get name profile),
                    email: (get email profile),
                    total-courses-enrolled: (get total-courses-enrolled profile),
                    total-courses-completed: (+ (get total-courses-completed profile) u1),
                    joined-at: (get joined-at profile)
                  }
                )
              )
              true
            )
            (ok new-progress)
          )
          ERR-INVALID-PROGRESS
        )
        ERR-COURSE-NOT-FOUND
      )
      ERR-NOT-ENROLLED
    )
  )
)

(define-public (update-last-accessed (course-id uint))
  (let ((enrollment (map-get? student-enrollments { student: tx-sender, course-id: course-id })))
    (match enrollment
      enrollment-data
      (begin
        (map-set student-enrollments
          { student: tx-sender, course-id: course-id }
          {
            enrolled-at: (get enrolled-at enrollment-data),
            completed-modules: (get completed-modules enrollment-data),
            progress-percentage: (get progress-percentage enrollment-data),
            is-completed: (get is-completed enrollment-data),
            last-accessed: burn-block-height
          }
        )
        (ok true)
      )
      ERR-NOT-ENROLLED
    )
  )
)
