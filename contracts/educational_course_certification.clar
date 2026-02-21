;; title: educational_course_certification
;; version: 1.0.0
;; summary: Smart contract for Educational Course Certification

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-CERTIFIED (err u409))
(define-constant ERR-INVALID-COURSE (err u400))
(define-constant ERR-INSUFFICIENT-SCORE (err u402))

(define-data-var total-courses uint u0)
(define-data-var total-certifications uint u0)

(define-map courses
  { course-id: uint }
  {
    course-name: (string-ascii 128),
    instructor: principal,
    passing-score: uint,
    created-block: uint,
    is-active: bool
  }
)

(define-map course-enrollments
  { course-id: uint, student: principal }
  {
    enrolled-block: uint,
    status: (string-ascii 32),
    score: (optional uint)
  }
)

(define-map certifications
  { course-id: uint, student: principal }
  {
    certification-id: uint,
    issued-block: uint,
    score: uint,
    certificate-url: (string-ascii 256)
  }
)

(define-map student-certificates
  { student: principal, cert-index: uint }
  { course-id: uint }
)

(define-read-only (get-course-details (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-enrollment-status (course-id uint) (student principal))
  (map-get? course-enrollments { course-id: course-id, student: student })
)

(define-read-only (get-certification (course-id uint) (student principal))
  (map-get? certifications { course-id: course-id, student: student })
)

(define-read-only (get-total-courses)
  (var-get total-courses)
)

(define-read-only (get-total-certifications)
  (var-get total-certifications)
)

(define-public (create-course (course-name (string-ascii 128)) (passing-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> passing-score u0) ERR-INVALID-COURSE)
    (asserts! (<= passing-score u100) ERR-INVALID-COURSE)
    (let ((new-course-id (+ (var-get total-courses) u1)))
      (map-set courses
        { course-id: new-course-id }
        {
          course-name: course-name,
          instructor: tx-sender,
          passing-score: passing-score,
          created-block: burn-block-height,
          is-active: true
        }
      )
      (var-set total-courses new-course-id)
      (ok new-course-id)
    )
  )
)

(define-public (enroll-student (course-id uint))
  (begin
    (asserts! (is-some (map-get? courses { course-id: course-id })) ERR-NOT-FOUND)
    (asserts! (is-none (map-get? course-enrollments { course-id: course-id, student: tx-sender })) ERR-ALREADY-CERTIFIED)
    (map-set course-enrollments
      { course-id: course-id, student: tx-sender }
      {
        enrolled-block: burn-block-height,
        status: "enrolled",
        score: none
      }
    )
    (ok true)
  )
)

(define-public (submit-course-completion (course-id uint) (score uint))
  (begin
    (asserts! (> score u0) ERR-INVALID-COURSE)
    (asserts! (<= score u100) ERR-INVALID-COURSE)
    (let ((enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: tx-sender }) ERR-NOT-FOUND)))
      (let ((course (unwrap! (map-get? courses { course-id: course-id }) ERR-NOT-FOUND)))
        (map-set course-enrollments
          { course-id: course-id, student: tx-sender }
          {
            enrolled-block: (get enrolled-block enrollment),
            status: "completed",
            score: (some score)
          }
        )
        (if (>= score (get passing-score course))
          (ok true)
          (err u402)
        )
      )
    )
  )
)

(define-public (issue-certification (course-id uint) (student principal) (certificate-url (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? certifications { course-id: course-id, student: student })) ERR-ALREADY-CERTIFIED)
    (let ((enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: student }) ERR-NOT-FOUND))
          (course (unwrap! (map-get? courses { course-id: course-id }) ERR-NOT-FOUND))
          (score (unwrap! (get score enrollment) ERR-INSUFFICIENT-SCORE)))
      (asserts! (>= score (get passing-score course)) ERR-INSUFFICIENT-SCORE)
      (let ((cert-id (+ (var-get total-certifications) u1)))
        (map-set certifications
          { course-id: course-id, student: student }
          {
            certification-id: cert-id,
            issued-block: burn-block-height,
            score: score,
            certificate-url: certificate-url
          }
        )
        (var-set total-certifications cert-id)
        (ok cert-id)
      )
    )
  )
)

(define-public (deactivate-course (course-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (let ((course (unwrap! (map-get? courses { course-id: course-id }) ERR-NOT-FOUND)))
      (map-set courses
        { course-id: course-id }
        (merge course { is-active: false })
      )
      (ok true)
    )
  )
)
