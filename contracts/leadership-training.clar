(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-not-authorized (err u103))

(define-map leader-profiles
    principal
    {
        name: (string-ascii 50),
        organization: (string-ascii 100),
        experience-level: (string-ascii 20),
        assessment-score: uint,
        enrolled: bool
    }
)

(define-map training-programs
    uint
    {
        title: (string-ascii 100),
        duration-weeks: uint,
        max-participants: uint,
        current-enrolled: uint,
        coordinator: principal,
        active: bool
    }
)

(define-map enrollments
    { leader: principal, program-id: uint }
    {
        enrolled-at: uint,
        progress-percentage: uint,
        coaching-sessions: uint,
        completion-status: (string-ascii 20)
    }
)

(define-data-var next-program-id uint u1)
(define-data-var total-leaders uint u0)

(define-public (register-leader (name (string-ascii 50)) (organization (string-ascii 100)) (experience-level (string-ascii 20)))
    (let ((leader tx-sender))
        (asserts! (is-none (map-get? leader-profiles leader)) err-already-exists)
        (map-set leader-profiles leader {
            name: name,
            organization: organization,
            experience-level: experience-level,
            assessment-score: u0,
            enrolled: false
        })
        (var-set total-leaders (+ (var-get total-leaders) u1))
        (ok true)
    )
)

(define-public (create-training-program (title (string-ascii 100)) (duration-weeks uint) (max-participants uint))
    (let ((program-id (var-get next-program-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set training-programs program-id {
            title: title,
            duration-weeks: duration-weeks,
            max-participants: max-participants,
            current-enrolled: u0,
            coordinator: tx-sender,
            active: true
        })
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
    )
)

(define-public (enroll-in-program (program-id uint))
    (let 
        (
            (leader tx-sender)
            (profile (unwrap! (map-get? leader-profiles leader) err-not-found))
            (program (unwrap! (map-get? training-programs program-id) err-not-found))
        )
        (asserts! (get active program) err-not-found)
        (asserts! (< (get current-enrolled program) (get max-participants program)) err-not-authorized)
        (map-set enrollments { leader: leader, program-id: program-id } {
            enrolled-at: stacks-block-height,
            progress-percentage: u0,
            coaching-sessions: u0,
            completion-status: "in-progress"
        })
        (map-set training-programs program-id (merge program { current-enrolled: (+ (get current-enrolled program) u1) }))
        (map-set leader-profiles leader (merge profile { enrolled: true }))
        (ok true)
    )
)

(define-public (update-assessment-score (leader principal) (score uint))
    (let ((profile (unwrap! (map-get? leader-profiles leader) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set leader-profiles leader (merge profile { assessment-score: score }))
        (ok true)
    )
)

(define-public (update-progress (leader principal) (program-id uint) (progress uint) (sessions uint))
    (let ((enrollment (unwrap! (map-get? enrollments { leader: leader, program-id: program-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set enrollments { leader: leader, program-id: program-id } (merge enrollment {
            progress-percentage: progress,
            coaching-sessions: sessions
        }))
        (ok true)
    )
)

(define-read-only (get-leader-profile (leader principal))
    (map-get? leader-profiles leader)
)

(define-read-only (get-training-program (program-id uint))
    (map-get? training-programs program-id)
)

(define-read-only (get-enrollment (leader principal) (program-id uint))
    (map-get? enrollments { leader: leader, program-id: program-id })
)

(define-read-only (get-total-leaders)
    (ok (var-get total-leaders))
)

