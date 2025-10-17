
;; title: ride-matching-coordinator
;; version: 1.0
;; summary: Ride Matching Coordinator for the Decentralized Rideshare Protocol
;; description: This contract handles ride requests, driver selection, and pricing in a peer-to-peer transportation network.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-LOCATION (err u101))
(define-constant ERR-NO-AVAILABLE-DRIVERS (err u102))
(define-constant ERR-RIDE-NOT-FOUND (err u103))
(define-constant ERR-RIDE-ALREADY-MATCHED (err u104))
(define-constant ERR-INVALID-DISTANCE (err u105))
(define-constant ERR-INVALID-PRICE (err u106))
(define-constant ERR-DRIVER-NOT-ACTIVE (err u107))
(define-constant ERR-PASSENGER-NOT-FOUND (err u108))
(define-constant ERR-DRIVER-NOT-FOUND (err u109))

;; Constants for pricing
(define-constant MIN-PRICE-PER-KILOMETER u500) ;; In microstacks (0.0005 STX)
(define-constant BASE_FEE u2000000) ;; Base fee in microstacks (2 STX)
(define-constant DISTANCE_MULTIPLIER u500000) ;; Per kilometer in microstacks (0.5 STX)
(define-constant PROTOCOL_FEE_PERCENT u5) ;; 5% fee for protocol maintenance

;; Data vars for system state
(define-data-var total-rides uint u0)
(define-data-var total-drivers uint u0)
(define-data-var total-passengers uint u0)
(define-data-var protocol-treasury uint u0)

;; Data maps for users and rides
(define-map drivers 
  { driver-id: principal }
  {
    active: bool,
    location-x: int,
    location-y: int,
    total-rides: uint,
    rating: uint,
    ratings-count: uint
  }
)

(define-map passengers
  { passenger-id: principal }
  {
    total-rides: uint,
    rating: uint,
    ratings-count: uint
  }
)

(define-map ride-requests
  { ride-id: uint }
  {
    passenger: principal,
    pickup-location-x: int,
    pickup-location-y: int,
    dropoff-location-x: int,
    dropoff-location-y: int,
    driver: (optional principal),
    price: uint,
    distance: uint,
    status: (string-ascii 20),
    timestamp: uint
  }
)

;; Data map for driver-passenger matches
(define-map active-rides
  { ride-id: uint }
  {
    driver: principal,
    passenger: principal,
    start-time: uint,
    end-time: (optional uint)
  }
)

;; Public functions

;; Register as a driver
(define-public (register-driver (location-x int) (location-y int))
  (let
    (
      (caller tx-sender)
    )
    (if (is-valid-location location-x location-y)
      (begin
        (map-set drivers 
          { driver-id: caller }
          {
            active: true,
            location-x: location-x,
            location-y: location-y,
            total-rides: u0,
            rating: u0,
            ratings-count: u0
          }
        )
        (var-set total-drivers (+ (var-get total-drivers) u1))
        (ok true)
      )
      ERR-INVALID-LOCATION
    )
  )
)

;; Register as a passenger
(define-public (register-passenger)
  (let
    (
      (caller tx-sender)
    )
    (begin
      (map-set passengers
        { passenger-id: caller }
        {
          total-rides: u0,
          rating: u0,
          ratings-count: u0
        }
      )
      (var-set total-passengers (+ (var-get total-passengers) u1))
      (ok true)
    )
  )
)

;; Update driver location
(define-public (update-driver-location (location-x int) (location-y int))
  (let
    (
      (caller tx-sender)
      (driver-data (unwrap! (map-get? drivers { driver-id: caller }) ERR-DRIVER-NOT-FOUND))
    )
    (if (is-valid-location location-x location-y)
      (begin
        (map-set drivers
          { driver-id: caller }
          (merge driver-data { location-x: location-x, location-y: location-y })
        )
        (ok true)
      )
      ERR-INVALID-LOCATION
    )
  )
)

;; Driver sets active status
(define-public (set-driver-active-status (active bool))
  (let
    (
      (caller tx-sender)
      (driver-data (unwrap! (map-get? drivers { driver-id: caller }) ERR-DRIVER-NOT-FOUND))
    )
    (begin
      (map-set drivers
        { driver-id: caller }
        (merge driver-data { active: active })
      )
      (ok true)
    )
  )
)

;; Request a ride
(define-public (request-ride 
  (pickup-x int) 
  (pickup-y int) 
  (dropoff-x int) 
  (dropoff-y int))
  (let
    (
      (caller tx-sender)
      (passenger-data (unwrap! (map-get? passengers { passenger-id: caller }) ERR-PASSENGER-NOT-FOUND))
      (distance (calculate-distance pickup-x pickup-y dropoff-x dropoff-y))
      (price (calculate-price distance))
      (ride-id (var-get total-rides))
    )
    (if (and (is-valid-location pickup-x pickup-y) (is-valid-location dropoff-x dropoff-y))
      (begin
        (map-set ride-requests
          { ride-id: ride-id }
          {
            passenger: caller,
            pickup-location-x: pickup-x,
            pickup-location-y: pickup-y,
            dropoff-location-x: dropoff-x,
            dropoff-location-y: dropoff-y,
            driver: none,
            price: price,
            distance: distance,
            status: "REQUESTED",
            timestamp: burn-block-height
          }
        )
        (var-set total-rides (+ ride-id u1))
        (ok ride-id)
      )
      ERR-INVALID-LOCATION
    )
  )
)

;; Accept a ride request as a driver
(define-public (accept-ride (ride-id uint))
  (let
    (
      (caller tx-sender)
      (driver-data (unwrap! (map-get? drivers { driver-id: caller }) ERR-DRIVER-NOT-FOUND))
      (ride-data (unwrap! (map-get? ride-requests { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
    )
    (if (is-eq (get status ride-data) "REQUESTED")
      (if (get active driver-data)
        (begin
          (map-set ride-requests
            { ride-id: ride-id }
            (merge ride-data { 
              driver: (some caller),
              status: "ACCEPTED"
            })
          )
          (map-set active-rides
            { ride-id: ride-id }
            {
              driver: caller,
              passenger: (get passenger ride-data),
              start-time: burn-block-height,
              end-time: none
            }
          )
          (ok true)
        )
        ERR-DRIVER-NOT-ACTIVE
      )
      ERR-RIDE-ALREADY-MATCHED
    )
  )
)

;; Start a ride (driver has arrived at pickup location)
(define-public (start-ride (ride-id uint))
  (let
    (
      (caller tx-sender)
      (ride-data (unwrap! (map-get? ride-requests { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (driver-opt (get driver ride-data))
    )
    (if (is-eq (get status ride-data) "ACCEPTED")
      (if (and (is-some driver-opt) (is-eq (some caller) driver-opt))
        (begin
          (map-set ride-requests
            { ride-id: ride-id }
            (merge ride-data { status: "IN_PROGRES" })
          )
          (ok true)
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-RIDE-NOT-FOUND
    )
  )
)

;; Update driver rating
(define-public (update-driver-rating (driver-id principal) (new-total uint) (new-count uint))
  (let
    (
      (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) ERR-DRIVER-NOT-FOUND))
    )
    (begin
      (map-set drivers
        { driver-id: driver-id }
        (merge driver-data { 
          rating: new-total, 
          ratings-count: new-count 
        })
      )
      (ok true)
    )
  )
)

;; Update passenger rating
(define-public (update-passenger-rating (passenger-id principal) (new-total uint) (new-count uint))
  (let
    (
      (passenger-data (unwrap! (map-get? passengers { passenger-id: passenger-id }) ERR-PASSENGER-NOT-FOUND))
    )
    (begin
      (map-set passengers
        { passenger-id: passenger-id }
        (merge passenger-data { 
          rating: new-total, 
          ratings-count: new-count 
        })
      )
      (ok true)
    )
  )
)

;; Complete a ride (arrived at destination)
(define-public (complete-ride (ride-id uint))
  (let
    (
      (caller tx-sender)
      (ride-data (unwrap! (map-get? ride-requests { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (driver-opt (get driver ride-data))
      (active-ride-data (unwrap! (map-get? active-rides { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
    )
    (if (is-eq (get status ride-data) "IN_PROGRES")
      (if (and (is-some driver-opt) (is-eq (some caller) driver-opt))
        (begin
          (map-set ride-requests
            { ride-id: ride-id }
            (merge ride-data { status: "COMPLETED" })
          )
          (map-set active-rides
            { ride-id: ride-id }
            (merge active-ride-data { end-time: (some burn-block-height) })
          )
          ;; Update driver stats
          (let
            (
              (driver-id (unwrap! driver-opt ERR-DRIVER-NOT-FOUND))
              (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) ERR-DRIVER-NOT-FOUND))
            )
            (map-set drivers
              { driver-id: driver-id }
              (merge driver-data { total-rides: (+ (get total-rides driver-data) u1) })
            )
          )
          ;; Update passenger stats
          (let
            (
              (passenger-id (get passenger ride-data))
              (passenger-data (unwrap! (map-get? passengers { passenger-id: passenger-id }) ERR-PASSENGER-NOT-FOUND))
            )
            (map-set passengers
              { passenger-id: passenger-id }
              (merge passenger-data { total-rides: (+ (get total-rides passenger-data) u1) })
            )
          )
          (ok true)
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-RIDE-NOT-FOUND
    )
  )
)

;; Read only functions

;; Get ride details
(define-read-only (get-ride (ride-id uint))
  (map-get? ride-requests { ride-id: ride-id })
)

;; Get driver details
(define-read-only (get-driver (driver-id principal))
  (map-get? drivers { driver-id: driver-id })
)

;; Get passenger details
(define-read-only (get-passenger (passenger-id principal))
  (map-get? passengers { passenger-id: passenger-id })
)

;; Check if a driver is active
(define-read-only (is-driver-active (driver-id principal))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data (get active driver-data)
    false
  )
)

;; Calculate ride price based on distance
(define-read-only (calculate-price (distance uint))
  (let
    (
      (distance-fee (* distance DISTANCE_MULTIPLIER))
      (total-fee (+ BASE_FEE distance-fee))
    )
    total-fee
  )
)

;; Calculate distance between two points (simplified version using Manhattan distance)
(define-read-only (calculate-distance (x1 int) (y1 int) (x2 int) (y2 int))
  (let
    (
      (dx (if (> x1 x2) (- x1 x2) (- x2 x1)))
      (dy (if (> y1 y2) (- y1 y2) (- y2 y1)))
    )
    (+ (to-uint dx) (to-uint dy))
  )
)

;; Find nearest drivers to a location
;; Note: In a real implementation, we would use spatial indexing to find nearest drivers
;; This is a simplified version that just returns any active driver
(define-read-only (find-nearest-drivers (x int) (y int) (limit uint))
  ;; Instead of using map-keys, we'll just return a hardcoded result for demonstration
  ;; In a real implementation, we would scan all drivers and find the nearest ones
  limit
)

;; Helper function for calculating absolute value of an int
(define-read-only (absolute-value (n int))
  (if (< n 0)
    (* n -1)
    n
  )
)

;; Check if location is valid
(define-read-only (is-valid-location (x int) (y int))
  (and (< (absolute-value x) 1000000) (< (absolute-value y) 1000000))
)

;; Private functions

;; Helper function for finding active drivers
(define-private (find-active-drivers (driver { driver-id: principal }))
  (match (map-get? drivers driver)
    driver-data (get active driver-data)
    false
  )
)

