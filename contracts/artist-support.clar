;; Neighborhood Arts Council - Artist Support Contract
;; Support local artists through funding, recognition, and professional development

(define-data-var artist-counter uint u0)
(define-data-var grant-counter uint u0)
(define-data-var admin principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u1300))
(define-constant ERR-ARTIST-NOT-FOUND (err u1301))
(define-constant ERR-GRANT-NOT-FOUND (err u1302))
(define-constant ERR-INSUFFICIENT-FUNDS (err u1303))
(define-constant ERR-INVALID-STATUS (err u1304))

(define-constant STATUS-PENDING u1)
(define-constant STATUS-APPROVED u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-REJECTED u4)

(define-map artist-profiles principal {
    artist-id: uint,
    name: (string-ascii 100),
    art-medium: (string-ascii 50),
    experience-level: uint,
    portfolio-url: (string-ascii 200),
    bio: (string-ascii 500),
    registration-date: uint,
    endorsements: uint,
    grants-received: uint,
    community-score: uint,
    verified: bool
})

(define-map grants uint {
    grant-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    amount: uint,
    recipient: (optional principal),
    status: uint,
    application-deadline: uint,
    completion-deadline: uint,
    milestones-total: uint,
    milestones-completed: uint,
    grant-category: (string-ascii 50),
    created-by: principal
})

(define-map grant-applications { grant-id: uint, applicant: principal } {
    proposal: (string-ascii 500),
    application-date: uint,
    budget-breakdown: (string-ascii 300),
    timeline: (string-ascii 200),
    references: (string-ascii 200)
})

(define-map artist-endorsements { endorser: principal, artist: principal } {
    endorsement-type: (string-ascii 50),
    message: (string-ascii 200),
    skill-rating: uint,
    date: uint,
    verified: bool
})

(define-map skill-development-programs uint {
    program-id: uint,
    title: (string-ascii 100),
    instructor: principal,
    skill-focus: (string-ascii 50),
    start-date: uint,
    duration-weeks: uint,
    max-participants: uint,
    current-participants: uint,
    cost: uint,
    certification-offered: bool
})

(define-public (register-artist (name (string-ascii 100)) (art-medium (string-ascii 50)) (experience-level uint) (portfolio-url (string-ascii 200)) (bio (string-ascii 500)))
    (let (
        (artist-id (+ (var-get artist-counter) u1))
    )
        (map-set artist-profiles tx-sender {
            artist-id: artist-id,
            name: name,
            art-medium: art-medium,
            experience-level: experience-level,
            portfolio-url: portfolio-url,
            bio: bio,
            registration-date: stacks-block-height,
            endorsements: u0,
            grants-received: u0,
            community-score: u50,
            verified: false
        })
        (var-set artist-counter artist-id)
        (ok artist-id)
    )
)

(define-public (create-grant (title (string-ascii 100)) (description (string-ascii 300)) (amount uint) (application-deadline uint) (completion-deadline uint) (grant-category (string-ascii 50)))
    (let (
        (grant-id (+ (var-get grant-counter) u1))
    )
        (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
        (map-set grants grant-id {
            grant-id: grant-id,
            title: title,
            description: description,
            amount: amount,
            recipient: none,
            status: STATUS-PENDING,
            application-deadline: application-deadline,
            completion-deadline: completion-deadline,
            milestones-total: u0,
            milestones-completed: u0,
            grant-category: grant-category,
            created-by: tx-sender
        })
        (var-set grant-counter grant-id)
        (ok grant-id)
    )
)

(define-public (apply-for-grant (grant-id uint) (proposal (string-ascii 500)) (budget-breakdown (string-ascii 300)) (timeline (string-ascii 200)) (references (string-ascii 200)))
    (let (
        (grant (unwrap! (map-get? grants grant-id) ERR-GRANT-NOT-FOUND))
        (artist (unwrap! (map-get? artist-profiles tx-sender) ERR-ARTIST-NOT-FOUND))
    )
        (asserts! (< stacks-block-height (get application-deadline grant)) ERR-INVALID-STATUS)
        (map-set grant-applications {grant-id: grant-id, applicant: tx-sender} {
            proposal: proposal,
            application-date: stacks-block-height,
            budget-breakdown: budget-breakdown,
            timeline: timeline,
            references: references
        })
        (ok true)
    )
)

(define-public (award-grant (grant-id uint) (recipient principal))
    (let (
        (grant (unwrap! (map-get? grants grant-id) ERR-GRANT-NOT-FOUND))
        (artist (unwrap! (map-get? artist-profiles recipient) ERR-ARTIST-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
        (map-set grants grant-id (merge grant {
            recipient: (some recipient),
            status: STATUS-APPROVED
        }))
        (map-set artist-profiles recipient (merge artist {
            grants-received: (+ (get grants-received artist) u1)
        }))
        (ok true)
    )
)

(define-public (endorse-artist (artist principal) (endorsement-type (string-ascii 50)) (message (string-ascii 200)) (skill-rating uint))
    (let (
        (artist-profile (unwrap! (map-get? artist-profiles artist) ERR-ARTIST-NOT-FOUND))
    )
        (asserts! (not (is-eq tx-sender artist)) ERR-UNAUTHORIZED)
        (map-set artist-endorsements {endorser: tx-sender, artist: artist} {
            endorsement-type: endorsement-type,
            message: message,
            skill-rating: skill-rating,
            date: stacks-block-height,
            verified: false
        })
        (map-set artist-profiles artist (merge artist-profile {
            endorsements: (+ (get endorsements artist-profile) u1),
            community-score: (+ (get community-score artist-profile) (/ skill-rating u2))
        }))
        (ok true)
    )
)

(define-public (create-skill-program (title (string-ascii 100)) (skill-focus (string-ascii 50)) (start-date uint) (duration-weeks uint) (max-participants uint) (cost uint) (certification-offered bool))
    (let (
        (program-id (+ (var-get grant-counter) u1))
    )
        (map-set skill-development-programs program-id {
            program-id: program-id,
            title: title,
            instructor: tx-sender,
            skill-focus: skill-focus,
            start-date: start-date,
            duration-weeks: duration-weeks,
            max-participants: max-participants,
            current-participants: u0,
            cost: cost,
            certification-offered: certification-offered
        })
        (ok program-id)
    )
)

(define-read-only (get-artist-profile (artist principal))
    (map-get? artist-profiles artist)
)

(define-read-only (get-grant (grant-id uint))
    (map-get? grants grant-id)
)

(define-read-only (get-grant-application (grant-id uint) (applicant principal))
    (map-get? grant-applications {grant-id: grant-id, applicant: applicant})
)

(define-read-only (get-endorsement (endorser principal) (artist principal))
    (map-get? artist-endorsements {endorser: endorser, artist: artist})
)

(define-read-only (get-skill-program (program-id uint))
    (map-get? skill-development-programs program-id)
)

(define-read-only (get-artist-count)
    (var-get artist-counter)
)

(define-read-only (get-grant-count)
    (var-get grant-counter)
)
