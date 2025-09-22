;; Neighborhood Arts Council - Cultural Programming Contract
;; Organize cultural events, programming calendar, and community engagement

(define-data-var event-counter uint u0)
(define-data-var program-counter uint u0)
(define-data-var admin principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u1500))
(define-constant ERR-EVENT-NOT-FOUND (err u1501))
(define-constant ERR-PROGRAM-NOT-FOUND (err u1502))
(define-constant ERR-INVALID-DATE (err u1503))
(define-constant ERR-CAPACITY-EXCEEDED (err u1504))

(define-constant EVENT-STATUS-PLANNED u1)
(define-constant EVENT-STATUS-ACTIVE u2)
(define-constant EVENT-STATUS-COMPLETED u3)
(define-constant EVENT-STATUS-CANCELLED u4)

(define-map cultural-events uint {
    event-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 400),
    organizer: principal,
    venue-id: uint,
    event-type: (string-ascii 50),
    start-date: uint,
    end-date: uint,
    max-capacity: uint,
    current-attendance: uint,
    ticket-price: uint,
    target-audience: (string-ascii 100),
    status: uint,
    community-impact-score: uint,
    budget-allocated: uint,
    revenue-generated: uint
})

(define-map event-registrations { event-id: uint, participant: principal } {
    registration-date: uint,
    attendance-confirmed: bool,
    feedback-rating: uint,
    feedback-text: (string-ascii 300)
})

(define-map programming-calendar uint {
    program-id: uint,
    program-name: (string-ascii 100),
    coordinator: principal,
    theme: (string-ascii 100),
    start-month: uint,
    duration-months: uint,
    events-planned: uint,
    events-completed: uint,
    total-budget: uint,
    community-engagement-target: uint,
    actual-engagement: uint,
    success-metrics: (string-ascii 200)
})

(define-map audience-development uint {
    campaign-id: uint,
    event-id: uint,
    outreach-method: (string-ascii 50),
    target-demographic: (string-ascii 100),
    reach: uint,
    engagement-rate: uint,
    conversion-rate: uint,
    cost: uint,
    coordinator: principal
})

(define-map cultural-impact-metrics uint {
    event-id: uint,
    attendance-rate: uint,
    community-participation: uint,
    artist-collaboration: uint,
    economic-impact: uint,
    social-cohesion-score: uint,
    educational-value: uint,
    cultural-preservation: uint,
    measured-date: uint
})

(define-public (create-cultural-event (title (string-ascii 100)) (description (string-ascii 400)) (venue-id uint) 
                                    (event-type (string-ascii 50)) (start-date uint) (end-date uint) 
                                    (max-capacity uint) (ticket-price uint) (target-audience (string-ascii 100)) 
                                    (budget-allocated uint))
    (let (
        (event-id (+ (var-get event-counter) u1))
    )
        (asserts! (< start-date end-date) ERR-INVALID-DATE)
        (map-set cultural-events event-id {
            event-id: event-id,
            title: title,
            description: description,
            organizer: tx-sender,
            venue-id: venue-id,
            event-type: event-type,
            start-date: start-date,
            end-date: end-date,
            max-capacity: max-capacity,
            current-attendance: u0,
            ticket-price: ticket-price,
            target-audience: target-audience,
            status: EVENT-STATUS-PLANNED,
            community-impact-score: u0,
            budget-allocated: budget-allocated,
            revenue-generated: u0
        })
        (var-set event-counter event-id)
        (ok event-id)
    )
)

(define-public (register-for-event (event-id uint))
    (let (
        (event (unwrap! (map-get? cultural-events event-id) ERR-EVENT-NOT-FOUND))
    )
        (asserts! (< (get current-attendance event) (get max-capacity event)) ERR-CAPACITY-EXCEEDED)
        (map-set event-registrations {event-id: event-id, participant: tx-sender} {
            registration-date: stacks-block-height,
            attendance-confirmed: false,
            feedback-rating: u0,
            feedback-text: ""
        })
        (map-set cultural-events event-id (merge event {
            current-attendance: (+ (get current-attendance event) u1)
        }))
        (ok true)
    )
)

(define-public (create-programming-calendar (program-name (string-ascii 100)) (theme (string-ascii 100)) 
                                          (start-month uint) (duration-months uint) (total-budget uint) 
                                          (community-engagement-target uint) (success-metrics (string-ascii 200)))
    (let (
        (program-id (+ (var-get program-counter) u1))
    )
        (map-set programming-calendar program-id {
            program-id: program-id,
            program-name: program-name,
            coordinator: tx-sender,
            theme: theme,
            start-month: start-month,
            duration-months: duration-months,
            events-planned: u0,
            events-completed: u0,
            total-budget: total-budget,
            community-engagement-target: community-engagement-target,
            actual-engagement: u0,
            success-metrics: success-metrics
        })
        (var-set program-counter program-id)
        (ok program-id)
    )
)

(define-public (launch-audience-development-campaign (event-id uint) (outreach-method (string-ascii 50)) 
                                                   (target-demographic (string-ascii 100)) (reach uint) (cost uint))
    (let (
        (campaign-id (+ (var-get event-counter) u1))
        (event (unwrap! (map-get? cultural-events event-id) ERR-EVENT-NOT-FOUND))
    )
        (map-set audience-development campaign-id {
            campaign-id: campaign-id,
            event-id: event-id,
            outreach-method: outreach-method,
            target-demographic: target-demographic,
            reach: reach,
            engagement-rate: u0,
            conversion-rate: u0,
            cost: cost,
            coordinator: tx-sender
        })
        (ok campaign-id)
    )
)

(define-public (record-cultural-impact (event-id uint) (attendance-rate uint) (community-participation uint) 
                                     (artist-collaboration uint) (economic-impact uint) (social-cohesion-score uint) 
                                     (educational-value uint) (cultural-preservation uint))
    (let (
        (event (unwrap! (map-get? cultural-events event-id) ERR-EVENT-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get organizer event)) ERR-UNAUTHORIZED)
        (map-set cultural-impact-metrics event-id {
            event-id: event-id,
            attendance-rate: attendance-rate,
            community-participation: community-participation,
            artist-collaboration: artist-collaboration,
            economic-impact: economic-impact,
            social-cohesion-score: social-cohesion-score,
            educational-value: educational-value,
            cultural-preservation: cultural-preservation,
            measured-date: stacks-block-height
        })
        (map-set cultural-events event-id (merge event {
            community-impact-score: (/ (+ attendance-rate community-participation artist-collaboration 
                                         economic-impact social-cohesion-score educational-value 
                                         cultural-preservation) u7)
        }))
        (ok true)
    )
)

(define-public (submit-event-feedback (event-id uint) (rating uint) (feedback-text (string-ascii 300)))
    (let (
        (registration (unwrap! (map-get? event-registrations {event-id: event-id, participant: tx-sender}) ERR-UNAUTHORIZED))
    )
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-UNAUTHORIZED)
        (map-set event-registrations {event-id: event-id, participant: tx-sender} (merge registration {
            feedback-rating: rating,
            feedback-text: feedback-text,
            attendance-confirmed: true
        }))
        (ok true)
    )
)

(define-read-only (get-cultural-event (event-id uint))
    (map-get? cultural-events event-id)
)

(define-read-only (get-event-registration (event-id uint) (participant principal))
    (map-get? event-registrations {event-id: event-id, participant: participant})
)

(define-read-only (get-programming-calendar (program-id uint))
    (map-get? programming-calendar program-id)
)

(define-read-only (get-audience-campaign (campaign-id uint))
    (map-get? audience-development campaign-id)
)

(define-read-only (get-cultural-impact (event-id uint))
    (map-get? cultural-impact-metrics event-id)
)

(define-read-only (get-event-count)
    (var-get event-counter)
)

(define-read-only (get-program-count)
    (var-get program-counter)
)
