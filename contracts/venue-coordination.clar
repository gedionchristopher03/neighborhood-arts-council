;; Neighborhood Arts Council - Venue Coordination Contract
;; Coordinate arts venues, bookings, and resource sharing

(define-data-var venue-counter uint u0)
(define-data-var booking-counter uint u0)
(define-data-var resource-counter uint u0)

(define-constant ERR-UNAUTHORIZED (err u1400))
(define-constant ERR-VENUE-NOT-FOUND (err u1401))
(define-constant ERR-BOOKING-CONFLICT (err u1402))
(define-constant ERR-BOOKING-NOT-FOUND (err u1403))
(define-constant ERR-RESOURCE-NOT-AVAILABLE (err u1404))

(define-constant BOOKING-STATUS-PENDING u1)
(define-constant BOOKING-STATUS-CONFIRMED u2)
(define-constant BOOKING-STATUS-CANCELLED u3)
(define-constant BOOKING-STATUS-COMPLETED u4)

(define-map venues uint {
    venue-id: uint,
    name: (string-ascii 100),
    venue-type: (string-ascii 50),
    owner: principal,
    address: (string-ascii 200),
    capacity: uint,
    hourly-rate: uint,
    amenities: (string-ascii 300),
    availability-schedule: (string-ascii 200),
    booking-requirements: (string-ascii 300),
    community-rating: uint,
    total-bookings: uint,
    verified: bool
})

(define-map venue-bookings uint {
    booking-id: uint,
    venue-id: uint,
    artist: principal,
    event-title: (string-ascii 100),
    event-description: (string-ascii 300),
    start-time: uint,
    end-time: uint,
    booking-date: uint,
    status: uint,
    total-cost: uint,
    deposit-paid: uint,
    event-type: (string-ascii 50),
    expected-attendance: uint
})

(define-map shared-resources uint {
    resource-id: uint,
    name: (string-ascii 100),
    resource-type: (string-ascii 50),
    owner: principal,
    description: (string-ascii 300),
    hourly-rate: uint,
    available: bool,
    condition: (string-ascii 50),
    usage-requirements: (string-ascii 200),
    location: (string-ascii 100)
})

(define-map resource-bookings { resource-id: uint, start-time: uint } {
    artist: principal,
    end-time: uint,
    booking-date: uint,
    total-cost: uint,
    purpose: (string-ascii 100)
})

(define-map venue-reviews { venue-id: uint, reviewer: principal } {
    rating: uint,
    review-text: (string-ascii 300),
    event-date: uint,
    review-date: uint,
    verified: bool
})

(define-public (register-venue (name (string-ascii 100)) (venue-type (string-ascii 50)) (address (string-ascii 200)) (capacity uint) 
                             (hourly-rate uint) (amenities (string-ascii 300)) (availability-schedule (string-ascii 200)) 
                             (booking-requirements (string-ascii 300)))
    (let (
        (venue-id (+ (var-get venue-counter) u1))
    )
        (map-set venues venue-id {
            venue-id: venue-id,
            name: name,
            venue-type: venue-type,
            owner: tx-sender,
            address: address,
            capacity: capacity,
            hourly-rate: hourly-rate,
            amenities: amenities,
            availability-schedule: availability-schedule,
            booking-requirements: booking-requirements,
            community-rating: u0,
            total-bookings: u0,
            verified: false
        })
        (var-set venue-counter venue-id)
        (ok venue-id)
    )
)

(define-public (book-venue (venue-id uint) (event-title (string-ascii 100)) (event-description (string-ascii 300)) 
                         (start-time uint) (end-time uint) (event-type (string-ascii 50)) (expected-attendance uint))
    (let (
        (venue (unwrap! (map-get? venues venue-id) ERR-VENUE-NOT-FOUND))
        (booking-id (+ (var-get booking-counter) u1))
        (duration (- end-time start-time))
        (total-cost (* duration (get hourly-rate venue)))
    )
        (asserts! (<= expected-attendance (get capacity venue)) ERR-UNAUTHORIZED)
        (map-set venue-bookings booking-id {
            booking-id: booking-id,
            venue-id: venue-id,
            artist: tx-sender,
            event-title: event-title,
            event-description: event-description,
            start-time: start-time,
            end-time: end-time,
            booking-date: stacks-block-height,
            status: BOOKING-STATUS-PENDING,
            total-cost: total-cost,
            deposit-paid: u0,
            event-type: event-type,
            expected-attendance: expected-attendance
        })
        (var-set booking-counter booking-id)
        (ok booking-id)
    )
)

(define-public (confirm-booking (booking-id uint))
    (let (
        (booking (unwrap! (map-get? venue-bookings booking-id) ERR-BOOKING-NOT-FOUND))
        (venue (unwrap! (map-get? venues (get venue-id booking)) ERR-VENUE-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get owner venue)) ERR-UNAUTHORIZED)
        (map-set venue-bookings booking-id (merge booking {
            status: BOOKING-STATUS-CONFIRMED
        }))
        (map-set venues (get venue-id booking) (merge venue {
            total-bookings: (+ (get total-bookings venue) u1)
        }))
        (ok true)
    )
)

(define-public (add-shared-resource (name (string-ascii 100)) (resource-type (string-ascii 50)) (description (string-ascii 300)) 
                                  (hourly-rate uint) (condition (string-ascii 50)) (usage-requirements (string-ascii 200)) 
                                  (location (string-ascii 100)))
    (let (
        (resource-id (+ (var-get resource-counter) u1))
    )
        (map-set shared-resources resource-id {
            resource-id: resource-id,
            name: name,
            resource-type: resource-type,
            owner: tx-sender,
            description: description,
            hourly-rate: hourly-rate,
            available: true,
            condition: condition,
            usage-requirements: usage-requirements,
            location: location
        })
        (var-set resource-counter resource-id)
        (ok resource-id)
    )
)

(define-public (book-resource (resource-id uint) (start-time uint) (end-time uint) (purpose (string-ascii 100)))
    (let (
        (resource (unwrap! (map-get? shared-resources resource-id) ERR-RESOURCE-NOT-AVAILABLE))
        (duration (- end-time start-time))
        (total-cost (* duration (get hourly-rate resource)))
    )
        (asserts! (get available resource) ERR-RESOURCE-NOT-AVAILABLE)
        (map-set resource-bookings {resource-id: resource-id, start-time: start-time} {
            artist: tx-sender,
            end-time: end-time,
            booking-date: stacks-block-height,
            total-cost: total-cost,
            purpose: purpose
        })
        (ok total-cost)
    )
)

(define-public (rate-venue (venue-id uint) (rating uint) (review-text (string-ascii 300)) (event-date uint))
    (let (
        (venue (unwrap! (map-get? venues venue-id) ERR-VENUE-NOT-FOUND))
        (current-rating (get community-rating venue))
        (total-bookings (get total-bookings venue))
        (new-rating (if (> total-bookings u0)
                       (/ (+ (* current-rating total-bookings) rating) (+ total-bookings u1))
                       rating))
    )
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-UNAUTHORIZED)
        (map-set venue-reviews {venue-id: venue-id, reviewer: tx-sender} {
            rating: rating,
            review-text: review-text,
            event-date: event-date,
            review-date: stacks-block-height,
            verified: false
        })
        (map-set venues venue-id (merge venue {
            community-rating: new-rating
        }))
        (ok new-rating)
    )
)

(define-read-only (get-venue (venue-id uint))
    (map-get? venues venue-id)
)

(define-read-only (get-booking (booking-id uint))
    (map-get? venue-bookings booking-id)
)

(define-read-only (get-shared-resource (resource-id uint))
    (map-get? shared-resources resource-id)
)

(define-read-only (get-resource-booking (resource-id uint) (start-time uint))
    (map-get? resource-bookings {resource-id: resource-id, start-time: start-time})
)

(define-read-only (get-venue-review (venue-id uint) (reviewer principal))
    (map-get? venue-reviews {venue-id: venue-id, reviewer: reviewer})
)

(define-read-only (get-venue-count)
    (var-get venue-counter)
)

(define-read-only (get-booking-count)
    (var-get booking-counter)
)

(define-read-only (get-resource-count)
    (var-get resource-counter)
)
