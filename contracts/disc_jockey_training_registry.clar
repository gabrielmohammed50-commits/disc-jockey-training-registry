;; title: disc_jockey_training_registry
;; version: 1.0.0
;; summary: Smart contract for Disc Jockey Training Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-LEVEL u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-djs uint u0)

(define-map dj-profiles
  { dj-id: uint }
  {
    name: (string-ascii 100),
    email: (string-ascii 100),
    skill-level: uint,
    registered-at: uint,
    hours-trained: uint,
    principal: principal
  }
)

(define-map training-courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 250),
    level-required: uint,
    created-at: uint
  }
)

(define-map dj-enrollments
  { dj-id: uint, course-id: uint }
  {
    enrolled-at: uint,
    completed: bool,
    hours-completed: uint
  }
)

(define-read-only (get-dj-profile (dj-id uint))
  (map-get? dj-profiles { dj-id: dj-id })
)

(define-read-only (get-course (course-id uint))
  (map-get? training-courses { course-id: course-id })
)

(define-read-only (get-enrollment (dj-id uint) (course-id uint))
  (map-get? dj-enrollments { dj-id: dj-id, course-id: course-id })
)

(define-public (register-dj (dj-id uint) (name (string-ascii 100)) (email (string-ascii 100)))
  (let ((existing (map-get? dj-profiles { dj-id: dj-id })))
    (if (is-some existing)
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set dj-profiles
          { dj-id: dj-id }
          {
            name: name,
            email: email,
            skill-level: u1,
            registered-at: burn-block-height,
            hours-trained: u0,
            principal: tx-sender
          }
        )
        (var-set total-djs (+ (var-get total-djs) u1))
        (ok dj-id)
      )
    )
  )
)

(define-public (create-course (course-id uint) (title (string-ascii 100)) (description (string-ascii 250)) (level-required uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (map-set training-courses
        { course-id: course-id }
        {
          title: title,
          description: description,
          level-required: level-required,
          created-at: burn-block-height
        }
      )
      (ok course-id)
    )
  )
)

(define-public (enroll-dj (dj-id uint) (course-id uint))
  (let (
    (dj-profile (map-get? dj-profiles { dj-id: dj-id }))
    (course (map-get? training-courses { course-id: course-id }))
  )
    (if (is-none dj-profile)
      (err ERR-NOT-FOUND)
      (if (is-none course)
        (err ERR-NOT-FOUND)
        (let (
          (dj-data (unwrap-panic dj-profile))
          (course-data (unwrap-panic course))
          (dj-level (get skill-level dj-data))
          (required-level (get level-required course-data))
        )
          (if (< dj-level required-level)
            (err ERR-INVALID-LEVEL)
            (begin
              (map-set dj-enrollments
                { dj-id: dj-id, course-id: course-id }
                {
                  enrolled-at: burn-block-height,
                  completed: false,
                  hours-completed: u0
                }
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (complete-training (dj-id uint) (course-id uint) (hours-trained uint))
  (let (
    (enrollment (map-get? dj-enrollments { dj-id: dj-id, course-id: course-id }))
    (dj-profile (map-get? dj-profiles { dj-id: dj-id }))
  )
    (if (is-none enrollment)
      (err ERR-NOT-FOUND)
      (if (is-none dj-profile)
        (err ERR-NOT-FOUND)
        (let (
          (enrollment-data (unwrap-panic enrollment))
          (dj-data (unwrap-panic dj-profile))
        )
          (begin
            (map-set dj-enrollments
              { dj-id: dj-id, course-id: course-id }
              {
                enrolled-at: (get enrolled-at enrollment-data),
                completed: true,
                hours-completed: hours-trained
              }
            )
            (map-set dj-profiles
              { dj-id: dj-id }
              {
                name: (get name dj-data),
                email: (get email dj-data),
                skill-level: (+ (get skill-level dj-data) u1),
                registered-at: (get registered-at dj-data),
                hours-trained: (+ (get hours-trained dj-data) hours-trained),
                principal: (get principal dj-data)
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)
