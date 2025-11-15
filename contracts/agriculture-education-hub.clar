;; Agriculture Education Hub
;; Manages urban farming curriculum, training, projects, and harvest distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-capacity-full (err u104))

;; Data Variables
(define-data-var instructor-counter uint u0)
(define-data-var course-counter uint u0)
(define-data-var project-counter uint u0)
(define-data-var harvest-counter uint u0)

;; Instructors
(define-map instructors
    uint
    {
        instructor: principal,
        specialization: (string-ascii 100),
        certification: (string-ascii 200),
        courses-taught: uint,
        verified: bool,
        joined-at: uint
    }
)

;; Courses
(define-map courses
    uint
    {
        title: (string-ascii 200),
        instructor-id: uint,
        skill-level: (string-ascii 20),
        duration-weeks: uint,
        capacity: uint,
        enrolled: uint,
        status: (string-ascii 20),
        certification-granted: bool,
        created-at: uint
    }
)

;; Student Enrollments
(define-map enrollments
    { course-id: uint, student: principal }
    {
        enrolled-at: uint,
        progress-percent: uint,
        completed: bool,
        certificate-issued: bool
    }
)

;; Garden Projects
(define-map garden-projects
    uint
    {
        name: (string-ascii 200),
        coordinator: principal,
        location: (string-ascii 100),
        project-type: (string-ascii 50),
        participants: uint,
        status: (string-ascii 20),
        harvest-distributed: uint,
        created-at: uint
    }
)

;; Project Participants
(define-map project-participants
    { project-id: uint, participant: principal }
    {
        joined-at: uint,
        hours-contributed: uint,
        harvests-received: uint,
        active: bool
    }
)

;; Harvest Records
(define-map harvests
    uint
    {
        project-id: uint,
        crop-type: (string-ascii 50),
        quantity: uint,
        harvest-date: uint,
        distributed: uint,
        remaining: uint,
        created-at: uint
    }
)

;; Student Progress
(define-map student-progress
    principal
    {
        courses-completed: uint,
        certifications-earned: uint,
        projects-joined: uint,
        total-hours: uint,
        skill-level: (string-ascii 20)
    }
)

;; Admins
(define-map admins principal bool)

;; Instructor by Principal
(define-map principal-to-instructor principal uint)

;; Public Functions

;; Instructor Management
(define-public (register-instructor
    (specialization (string-ascii 100))
    (certification (string-ascii 200)))
    (let
        ((instructor-id (+ (var-get instructor-counter) u1)))
        (asserts! (is-none (map-get? principal-to-instructor tx-sender)) err-already-exists)
        (map-set instructors instructor-id {
            instructor: tx-sender,
            specialization: specialization,
            certification: certification,
            courses-taught: u0,
            verified: false,
            joined-at: stacks-block-height
        })
        (map-set principal-to-instructor tx-sender instructor-id)
        (var-set instructor-counter instructor-id)
        (ok instructor-id)
    )
)

(define-public (verify-instructor (instructor-id uint))
    (let
        ((instructor (unwrap! (map-get? instructors instructor-id) err-not-found)))
        (asserts! (is-admin tx-sender) err-unauthorized)
        (map-set instructors instructor-id 
            (merge instructor { verified: true }))
        (ok true)
    )
)

;; Course Management
(define-public (create-course
    (title (string-ascii 200))
    (skill-level (string-ascii 20))
    (duration-weeks uint)
    (capacity uint)
    (certification-granted bool))
    (let
        ((course-id (+ (var-get course-counter) u1))
         (instructor-id (unwrap! (map-get? principal-to-instructor tx-sender) err-not-found))
         (instructor (unwrap! (map-get? instructors instructor-id) err-not-found)))
        (asserts! (get verified instructor) err-unauthorized)
        (map-set courses course-id {
            title: title,
            instructor-id: instructor-id,
            skill-level: skill-level,
            duration-weeks: duration-weeks,
            capacity: capacity,
            enrolled: u0,
            status: "open",
            certification-granted: certification-granted,
            created-at: stacks-block-height
        })
        (var-set course-counter course-id)
        (map-set instructors instructor-id 
            (merge instructor { courses-taught: (+ (get courses-taught instructor) u1) }))
        (ok course-id)
    )
)

(define-public (enroll-in-course (course-id uint))
    (let
        ((course (unwrap! (map-get? courses course-id) err-not-found)))
        (asserts! (is-none (map-get? enrollments { course-id: course-id, student: tx-sender })) err-already-exists)
        (asserts! (< (get enrolled course) (get capacity course)) err-capacity-full)
        (asserts! (is-eq (get status course) "open") err-unauthorized)
        (map-set enrollments { course-id: course-id, student: tx-sender }
            {
                enrolled-at: stacks-block-height,
                progress-percent: u0,
                completed: false,
                certificate-issued: false
            })
        (map-set courses course-id 
            (merge course { enrolled: (+ (get enrolled course) u1) }))
        (ok true)
    )
)

(define-public (update-student-progress 
    (course-id uint)
    (student principal)
    (progress-percent uint))
    (let
        ((course (unwrap! (map-get? courses course-id) err-not-found))
         (enrollment (unwrap! (map-get? enrollments { course-id: course-id, student: student }) err-not-found))
         (instructor-id (get instructor-id course))
         (instructor (unwrap! (map-get? instructors instructor-id) err-not-found)))
        (asserts! (is-eq (get instructor instructor) tx-sender) err-unauthorized)
        (asserts! (<= progress-percent u100) err-unauthorized)
        (map-set enrollments { course-id: course-id, student: student }
            (merge enrollment { progress-percent: progress-percent }))
        (ok true)
    )
)

(define-public (complete-course 
    (course-id uint)
    (student principal))
    (let
        ((course (unwrap! (map-get? courses course-id) err-not-found))
         (enrollment (unwrap! (map-get? enrollments { course-id: course-id, student: student }) err-not-found))
         (instructor-id (get instructor-id course))
         (instructor (unwrap! (map-get? instructors instructor-id) err-not-found)))
        (asserts! (is-eq (get instructor instructor) tx-sender) err-unauthorized)
        (map-set enrollments { course-id: course-id, student: student }
            (merge enrollment { 
                completed: true,
                certificate-issued: (get certification-granted course),
                progress-percent: u100
            }))
        (update-student-courses student (get certification-granted course))
        (ok true)
    )
)

;; Garden Project Management
(define-public (create-garden-project
    (name (string-ascii 200))
    (location (string-ascii 100))
    (project-type (string-ascii 50)))
    (let
        ((project-id (+ (var-get project-counter) u1)))
        (map-set garden-projects project-id {
            name: name,
            coordinator: tx-sender,
            location: location,
            project-type: project-type,
            participants: u1,
            status: "active",
            harvest-distributed: u0,
            created-at: stacks-block-height
        })
        (map-set project-participants { project-id: project-id, participant: tx-sender }
            {
                joined-at: stacks-block-height,
                hours-contributed: u0,
                harvests-received: u0,
                active: true
            })
        (var-set project-counter project-id)
        (update-student-projects tx-sender)
        (ok project-id)
    )
)

(define-public (join-garden-project (project-id uint))
    (let
        ((project (unwrap! (map-get? garden-projects project-id) err-not-found)))
        (asserts! (is-none (map-get? project-participants { project-id: project-id, participant: tx-sender })) err-already-exists)
        (asserts! (is-eq (get status project) "active") err-unauthorized)
        (map-set project-participants { project-id: project-id, participant: tx-sender }
            {
                joined-at: stacks-block-height,
                hours-contributed: u0,
                harvests-received: u0,
                active: true
            })
        (map-set garden-projects project-id 
            (merge project { participants: (+ (get participants project) u1) }))
        (update-student-projects tx-sender)
        (ok true)
    )
)

(define-public (log-contribution-hours 
    (project-id uint)
    (participant principal)
    (hours uint))
    (let
        ((project (unwrap! (map-get? garden-projects project-id) err-not-found))
         (participation (unwrap! (map-get? project-participants { project-id: project-id, participant: participant }) err-not-found)))
        (asserts! (is-eq (get coordinator project) tx-sender) err-unauthorized)
        (map-set project-participants { project-id: project-id, participant: participant }
            (merge participation { hours-contributed: (+ (get hours-contributed participation) hours) }))
        (update-student-hours participant hours)
        (ok true)
    )
)

;; Harvest Management
(define-public (record-harvest
    (project-id uint)
    (crop-type (string-ascii 50))
    (quantity uint))
    (let
        ((harvest-id (+ (var-get harvest-counter) u1))
         (project (unwrap! (map-get? garden-projects project-id) err-not-found)))
        (asserts! (is-eq (get coordinator project) tx-sender) err-unauthorized)
        (map-set harvests harvest-id {
            project-id: project-id,
            crop-type: crop-type,
            quantity: quantity,
            harvest-date: stacks-block-height,
            distributed: u0,
            remaining: quantity,
            created-at: stacks-block-height
        })
        (var-set harvest-counter harvest-id)
        (ok harvest-id)
    )
)

(define-public (distribute-harvest 
    (harvest-id uint)
    (participant principal)
    (amount uint))
    (let
        ((harvest (unwrap! (map-get? harvests harvest-id) err-not-found))
         (project (unwrap! (map-get? garden-projects (get project-id harvest)) err-not-found))
         (participation (unwrap! (map-get? project-participants { project-id: (get project-id harvest), participant: participant }) err-not-found)))
        (asserts! (is-eq (get coordinator project) tx-sender) err-unauthorized)
        (asserts! (<= amount (get remaining harvest)) err-unauthorized)
        (map-set harvests harvest-id 
            (merge harvest { 
                distributed: (+ (get distributed harvest) amount),
                remaining: (- (get remaining harvest) amount)
            }))
        (map-set project-participants { project-id: (get project-id harvest), participant: participant }
            (merge participation { harvests-received: (+ (get harvests-received participation) amount) }))
        (map-set garden-projects (get project-id harvest)
            (merge project { harvest-distributed: (+ (get harvest-distributed project) amount) }))
        (ok true)
    )
)

;; Admin Functions
(define-public (add-admin (admin principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set admins admin true)
        (ok true)
    )
)

;; Read-Only Functions
(define-read-only (get-instructor (instructor-id uint))
    (map-get? instructors instructor-id)
)

(define-read-only (get-course (course-id uint))
    (map-get? courses course-id)
)

(define-read-only (get-enrollment (course-id uint) (student principal))
    (map-get? enrollments { course-id: course-id, student: student })
)

(define-read-only (get-project (project-id uint))
    (map-get? garden-projects project-id)
)

(define-read-only (get-harvest (harvest-id uint))
    (map-get? harvests harvest-id)
)

(define-read-only (get-student-progress (student principal))
    (default-to 
        { courses-completed: u0, certifications-earned: u0, projects-joined: u0, total-hours: u0, skill-level: "beginner" }
        (map-get? student-progress student))
)

(define-read-only (is-admin (user principal))
    (default-to false (map-get? admins user))
)

;; Private Functions
(define-private (update-student-courses (student principal) (certification bool))
    (let
        ((progress (get-student-progress student)))
        (map-set student-progress student 
            (merge progress { 
                courses-completed: (+ (get courses-completed progress) u1),
                certifications-earned: (if certification (+ (get certifications-earned progress) u1) (get certifications-earned progress))
            }))
    )
)

(define-private (update-student-projects (student principal))
    (let
        ((progress (get-student-progress student)))
        (map-set student-progress student 
            (merge progress { projects-joined: (+ (get projects-joined progress) u1) }))
    )
)

(define-private (update-student-hours (student principal) (hours uint))
    (let
        ((progress (get-student-progress student)))
        (map-set student-progress student 
            (merge progress { total-hours: (+ (get total-hours progress) hours) }))
    )
)

;; Initialize
(map-set admins contract-owner true)
