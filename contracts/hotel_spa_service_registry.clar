;; title: hotel_spa_service_registry
;; version: 1.0.0
;; summary: Smart contract for Hotel Spa Service Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE u409)

(define-data-var service-counter uint u0)
(define-data-var therapist-counter uint u0)

(define-map services
  { service-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    price-cents: uint,
    duration-minutes: uint,
    active: bool,
    created-at: uint,
    owner: principal
  }
)

(define-map therapists
  { therapist-id: uint }
  {
    name: (string-ascii 50),
    specialization: (string-ascii 100),
    hourly-rate-cents: uint,
    available: bool,
    created-at: uint,
    owner: principal
  }
)

(define-map service-assignments
  { service-id: uint, therapist-id: uint }
  { assigned-at: uint }
)

(define-map booking-history
  { booking-id: uint }
  {
    service-id: uint,
    therapist-id: uint,
    client: principal,
    booking-date: uint,
    completed: bool
  }
)

(define-public (register-service (name (string-ascii 50)) (description (string-ascii 200)) (price-cents uint) (duration-minutes uint))
  (let
    ((service-id (var-get service-counter)))
    (if (and (> (len name) u0) (> duration-minutes u0))
      (begin
        (map-set services
          { service-id: service-id }
          {
            name: name,
            description: description,
            price-cents: price-cents,
            duration-minutes: duration-minutes,
            active: true,
            created-at: burn-block-height,
            owner: tx-sender
          }
        )
        (var-set service-counter (+ service-id u1))
        (ok service-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (register-therapist (name (string-ascii 50)) (specialization (string-ascii 100)) (hourly-rate-cents uint))
  (let
    ((therapist-id (var-get therapist-counter)))
    (if (> (len name) u0)
      (begin
        (map-set therapists
          { therapist-id: therapist-id }
          {
            name: name,
            specialization: specialization,
            hourly-rate-cents: hourly-rate-cents,
            available: true,
            created-at: burn-block-height,
            owner: tx-sender
          }
        )
        (var-set therapist-counter (+ therapist-id u1))
        (ok therapist-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (assign-therapist-to-service (service-id uint) (therapist-id uint))
  (let
    ((service (map-get? services { service-id: service-id }))
     (therapist (map-get? therapists { therapist-id: therapist-id })))
    (match service
      service-data (match therapist
        therapist-data (if (is-eq (get owner service-data) tx-sender)
          (begin
            (map-set service-assignments
              { service-id: service-id, therapist-id: therapist-id }
              { assigned-at: burn-block-height }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let
    ((service (map-get? services { service-id: service-id })))
    (match service
      service-data (if (is-eq (get owner service-data) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (book-service (service-id uint) (therapist-id uint))
  (let
    ((booking-id u0)
     (service (map-get? services { service-id: service-id }))
     (therapist (map-get? therapists { therapist-id: therapist-id })))
    (match service
      service-data (match therapist
        therapist-data (if (and (get active service-data) (get available therapist-data))
          (begin
            (map-set booking-history
              { booking-id: booking-id }
              {
                service-id: service-id,
                therapist-id: therapist-id,
                client: tx-sender,
                booking-date: burn-block-height,
                completed: false
              }
            )
            (ok booking-id)
          )
          (err ERR-INVALID-INPUT)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service-info (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-therapist-info (therapist-id uint))
  (map-get? therapists { therapist-id: therapist-id })
)

(define-read-only (get-service-assignment (service-id uint) (therapist-id uint))
  (map-get? service-assignments { service-id: service-id, therapist-id: therapist-id })
)
