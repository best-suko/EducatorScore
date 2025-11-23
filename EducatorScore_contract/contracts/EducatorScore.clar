;; title: EducatorScore
;; version: 1.0.0
;; summary: Blockchain educator reputation contract tracking course completion rates, student outcomes, and knowledge verification
;; description: This contract manages educator profiles, courses, student enrollments, assessments, and reputation scores based on verifiable on-chain data

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-not-enrolled (err u105))
(define-constant err-already-completed (err u106))
(define-constant err-course-inactive (err u107))
(define-constant err-oracle-only (err u108))

;; data vars
(define-data-var next-educator-id uint u1)
(define-data-var next-course-id uint u1)
(define-data-var next-assessment-id uint u1)

;; data maps

;; Educator profiles with reputation metrics
(define-map educators
    principal
    {
        educator-id: uint,
        name: (string-ascii 100),
        total-courses: uint,
        total-students: uint,
        total-completions: uint,
        reputation-score: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; Courses offered by educators
(define-map courses
    uint
    {
        educator: principal,
        title: (string-ascii 200),
        description: (string-ascii 500),
        enrollment-count: uint,
        completion-count: uint,
        total-assessment-score: uint,
        assessment-count: uint,
        is-active: bool,
        created-at: uint
    }
)

;; Student enrollment tracking
(define-map enrollments
    {student: principal, course-id: uint}
    {
        enrolled-at: uint,
        completed: bool,
        completion-date: (optional uint),
        final-score: (optional uint)
    }
)

;; Assessment records from on-chain oracles
(define-map assessments
    uint
    {
        course-id: uint,
        student: principal,
        oracle: principal,
        score: uint,
        passed: bool,
        verified-at: uint,
        metadata: (string-ascii 256)
    }
)

;; Authorized assessment oracles
(define-map authorized-oracles
    principal
    bool
)

;; Track course IDs by educator
(define-map educator-courses
    {educator: principal, index: uint}
    uint
)

;; public functions

;; Register as an educator
(define-public (register-educator (name (string-ascii 100)))
    (let
        (
            (educator-principal tx-sender)
            (educator-id (var-get next-educator-id))
        )
        (asserts! (is-none (map-get? educators educator-principal)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-input)

        (map-set educators
            educator-principal
            {
                educator-id: educator-id,
                name: name,
                total-courses: u0,
                total-students: u0,
                total-completions: u0,
                reputation-score: u0,
                is-active: true,
                registered-at: stacks-block-height
            }
        )
        (var-set next-educator-id (+ educator-id u1))
        (ok educator-id)
    )
)

;; Create a new course
(define-public (create-course (title (string-ascii 200)) (description (string-ascii 500)))
    (let
        (
            (educator-principal tx-sender)
            (course-id (var-get next-course-id))
            (educator-data (unwrap! (map-get? educators educator-principal) err-not-found))
            (course-index (get total-courses educator-data))
        )
        (asserts! (get is-active educator-data) err-unauthorized)
        (asserts! (> (len title) u0) err-invalid-input)

        (map-set courses
            course-id
            {
                educator: educator-principal,
                title: title,
                description: description,
                enrollment-count: u0,
                completion-count: u0,
                total-assessment-score: u0,
                assessment-count: u0,
                is-active: true,
                created-at: stacks-block-height
            }
        )

        ;; Track course ID for educator
        (map-set educator-courses
            {educator: educator-principal, index: course-index}
            course-id
        )

        ;; Update educator stats
        (map-set educators
            educator-principal
            (merge educator-data {total-courses: (+ (get total-courses educator-data) u1)})
        )

        (var-set next-course-id (+ course-id u1))
        (ok course-id)
    )
)

;; Enroll in a course
(define-public (enroll-course (course-id uint))
    (let
        (
            (student tx-sender)
            (course-data (unwrap! (map-get? courses course-id) err-not-found))
            (educator-data (unwrap! (map-get? educators (get educator course-data)) err-not-found))
        )
        (asserts! (get is-active course-data) err-course-inactive)
        (asserts! (is-none (map-get? enrollments {student: student, course-id: course-id})) err-already-exists)

        ;; Create enrollment record
        (map-set enrollments
            {student: student, course-id: course-id}
            {
                enrolled-at: stacks-block-height,
                completed: false,
                completion-date: none,
                final-score: none
            }
        )

        ;; Update course enrollment count
        (map-set courses
            course-id
            (merge course-data {enrollment-count: (+ (get enrollment-count course-data) u1)})
        )

        ;; Update educator student count
        (map-set educators
            (get educator course-data)
            (merge educator-data {total-students: (+ (get total-students educator-data) u1)})
        )

        (ok true)
    )
)

;; Submit assessment result (oracle only)
(define-public (submit-assessment
    (course-id uint)
    (student principal)
    (score uint)
    (metadata (string-ascii 256)))
    (let
        (
            (oracle tx-sender)
            (assessment-id (var-get next-assessment-id))
            (course-data (unwrap! (map-get? courses course-id) err-not-found))
            (enrollment-data (unwrap! (map-get? enrollments {student: student, course-id: course-id}) err-not-enrolled))
            (passed (>= score u70))
        )
        (asserts! (default-to false (map-get? authorized-oracles oracle)) err-oracle-only)
        (asserts! (<= score u100) err-invalid-input)
        (asserts! (not (get completed enrollment-data)) err-already-completed)

        ;; Record assessment
        (map-set assessments
            assessment-id
            {
                course-id: course-id,
                student: student,
                oracle: oracle,
                score: score,
                passed: passed,
                verified-at: stacks-block-height,
                metadata: metadata
            }
        )

        ;; Update course statistics
        (map-set courses
            course-id
            (merge course-data {
                total-assessment-score: (+ (get total-assessment-score course-data) score),
                assessment-count: (+ (get assessment-count course-data) u1)
            })
        )

        (var-set next-assessment-id (+ assessment-id u1))

        ;; If passed, mark as completed
        (if passed
            (complete-course course-id student)
            (ok true)
        )
    )
)

;; Complete a course (internal or after passing assessment)
(define-private (complete-course (course-id uint) (student principal))
    (let
        (
            (course-data (unwrap! (map-get? courses course-id) err-not-found))
            (enrollment-data (unwrap! (map-get? enrollments {student: student, course-id: course-id}) err-not-enrolled))
            (educator-data (unwrap! (map-get? educators (get educator course-data)) err-not-found))
        )
        (asserts! (not (get completed enrollment-data)) err-already-completed)

        ;; Update enrollment
        (map-set enrollments
            {student: student, course-id: course-id}
            (merge enrollment-data {
                completed: true,
                completion-date: (some stacks-block-height)
            })
        )

        ;; Update course completion count
        (map-set courses
            course-id
            (merge course-data {completion-count: (+ (get completion-count course-data) u1)})
        )

        ;; Update educator completion count
        (map-set educators
            (get educator course-data)
            (merge educator-data {total-completions: (+ (get total-completions educator-data) u1)})
        )

        ;; Recalculate educator reputation
        (try! (update-educator-reputation (get educator course-data)))

        (ok true)
    )
)

;; Update educator reputation score based on metrics
(define-private (update-educator-reputation (educator principal))
    (let
        (
            (educator-data (unwrap! (map-get? educators educator) err-not-found))
            (total-students (get total-students educator-data))
            (total-completions (get total-completions educator-data))
            ;; Reputation = (completions / students) * 100, capped at 100
            (completion-rate (if (> total-students u0)
                (/ (* total-completions u100) total-students)
                u0
            ))
            (reputation-score (if (> completion-rate u100) u100 completion-rate))
        )
        (map-set educators
            educator
            (merge educator-data {reputation-score: reputation-score})
        )
        (ok reputation-score)
    )
)

;; Authorize an assessment oracle (owner only)
(define-public (authorize-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-oracles oracle true)
        (ok true)
    )
)

;; Revoke oracle authorization (owner only)
(define-public (revoke-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-delete authorized-oracles oracle)
        (ok true)
    )
)

;; Deactivate a course (educator only)
(define-public (deactivate-course (course-id uint))
    (let
        (
            (course-data (unwrap! (map-get? courses course-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get educator course-data)) err-unauthorized)
        (map-set courses
            course-id
            (merge course-data {is-active: false})
        )
        (ok true)
    )
)

;; read only functions

;; Get educator profile
(define-read-only (get-educator (educator principal))
    (ok (map-get? educators educator))
)

;; Get course details
(define-read-only (get-course (course-id uint))
    (ok (map-get? courses course-id))
)

;; Get enrollment status
(define-read-only (get-enrollment (student principal) (course-id uint))
    (ok (map-get? enrollments {student: student, course-id: course-id}))
)

;; Get assessment details
(define-read-only (get-assessment (assessment-id uint))
    (ok (map-get? assessments assessment-id))
)

;; Check if oracle is authorized
(define-read-only (is-authorized-oracle (oracle principal))
    (ok (default-to false (map-get? authorized-oracles oracle)))
)

;; Calculate course completion rate
(define-read-only (get-course-completion-rate (course-id uint))
    (match (map-get? courses course-id)
        course-data
            (let
                (
                    (enrollment-total (get enrollment-count course-data))
                    (completions (get completion-count course-data))
                )
                (ok (if (> enrollment-total u0)
                    (/ (* completions u100) enrollment-total)
                    u0
                ))
            )
        err-not-found
    )
)

;; Calculate average assessment score for a course
(define-read-only (get-course-average-score (course-id uint))
    (match (map-get? courses course-id)
        course-data
            (let
                (
                    (total-score (get total-assessment-score course-data))
                    (count (get assessment-count course-data))
                )
                (ok (if (> count u0)
                    (/ total-score count)
                    u0
                ))
            )
        err-not-found
    )
)

;; Get educator course by index
(define-read-only (get-educator-course (educator principal) (index uint))
    (ok (map-get? educator-courses {educator: educator, index: index}))
)

;; Get educator reputation score
(define-read-only (get-reputation-score (educator principal))
    (match (map-get? educators educator)
        educator-data (ok (get reputation-score educator-data))
        err-not-found
    )
)
