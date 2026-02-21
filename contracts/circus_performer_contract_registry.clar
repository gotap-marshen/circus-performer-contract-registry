;; title: circus_performer_contract_registry
;; version: 1.0.0
;; summary: Smart contract for Circus Performer Contract Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-performers uint u0)
(define-data-var registry-active bool true)

(define-map performers
  { performer-id: uint }
  {
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    hourly-rate: uint,
    active: bool,
    created-at: uint,
    owner: principal
  }
)

(define-map performance-contracts
  { contract-id: uint }
  {
    performer-id: uint,
    event-name: (string-ascii 100),
    duration-hours: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map performer-ratings
  { performer-id: uint }
  {
    total-reviews: uint,
    average-rating: uint,
    last-updated: uint
  }
)

(define-read-only (get-performer-info (performer-id uint))
  (map-get? performers { performer-id: performer-id })
)

(define-read-only (get-contract-details (contract-id uint))
  (map-get? performance-contracts { contract-id: contract-id })
)

(define-read-only (get-performer-rating (performer-id uint))
  (map-get? performer-ratings { performer-id: performer-id })
)

(define-public (register-performer (name (string-ascii 100)) (specialty (string-ascii 50)) (hourly-rate uint))
  (let
    (
      (performer-id (+ (var-get total-performers) u1))
    )
    (if (not (var-get registry-active))
      (err ERR-UNAUTHORIZED)
      (if (or (> (len name) u100) (> (len specialty) u50))
        (err ERR-INVALID-INPUT)
        (begin
          (map-set performers
            { performer-id: performer-id }
            {
              name: name,
              specialty: specialty,
              hourly-rate: hourly-rate,
              active: true,
              created-at: burn-block-height,
              owner: tx-sender
            }
          )
          (var-set total-performers performer-id)
          (ok performer-id)
        )
      )
    )
  )
)

(define-public (create-performance-contract (performer-id uint) (event-name (string-ascii 100)) (duration-hours uint))
  (let
    (
      (contract-id (+ (var-get total-performers) u100))
      (performer (map-get? performers { performer-id: performer-id }))
    )
    (match performer
      performer-data
      (let
        (
          (cost (* duration-hours (get hourly-rate performer-data)))
        )
        (map-set performance-contracts
          { contract-id: contract-id }
          {
            performer-id: performer-id,
            event-name: event-name,
            duration-hours: duration-hours,
            total-cost: cost,
            status: "pending",
            created-at: burn-block-height
          }
        )
        (ok contract-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-contract-status (contract-id uint) (new-status (string-ascii 20)))
  (let
    (
      (contract (map-get? performance-contracts { contract-id: contract-id }))
    )
    (match contract
      contract-data
      (begin
        (map-set performance-contracts
          { contract-id: contract-id }
          (merge contract-data { status: new-status })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-performer (performer-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-INPUT)
    (let
      (
        (current-rating (map-get? performer-ratings { performer-id: performer-id }))
      )
      (match current-rating
        rating-data
        (begin
          (map-set performer-ratings
            { performer-id: performer-id }
            {
              total-reviews: (+ (get total-reviews rating-data) u1),
              average-rating: (/ (+ (* (get average-rating rating-data) (get total-reviews rating-data)) rating) (+ (get total-reviews rating-data) u1)),
              last-updated: burn-block-height
            }
          )
          (ok true)
        )
        (begin
          (map-set performer-ratings
            { performer-id: performer-id }
            {
              total-reviews: u1,
              average-rating: rating,
              last-updated: burn-block-height
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-performer (performer-id uint))
  (let
    (
      (performer (map-get? performers { performer-id: performer-id }))
    )
    (match performer
      performer-data
      (if (not (is-eq tx-sender (get owner performer-data)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set performers
            { performer-id: performer-id }
            (merge performer-data { active: false })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
