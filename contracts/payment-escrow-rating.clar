
;; title: payment-escrow-rating
;; version: 1.0
;; summary: Payment Escrow and Rating System for the Decentralized Rideshare Protocol
;; description: This contract manages payment escrow, fund releases, and the two-way rating system for drivers and passengers.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ESCROW-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-ALREADY-PAID (err u103))
(define-constant ERR-RIDE-NOT-COMPLETED (err u104))
(define-constant ERR-INVALID-RATING (err u105))
(define-constant ERR-ALREADY-RATED (err u106))
(define-constant ERR-RIDE-NOT-FOUND (err u107))
(define-constant ERR-DISPUTE-NOT-FOUND (err u108))
(define-constant ERR-NO-ARBITRATOR (err u109))
(define-constant ERR-DISPUTE-ALREADY-RESOLVED (err u110))
(define-constant ERR-PASSENGER-NOT-FOUND (err u111))
(define-constant ERR-DRIVER-NOT-FOUND (err u112))

;; Constants for protocol operation
(define-constant PROTOCOL-ADDRESS 'ST000000000000000000002AMW42H)
(define-constant RATING-MIN u1)
(define-constant RATING-MAX u5)
(define-constant PROTOCOL-FEE-PERCENT u5) ;; 5% fee for protocol maintenance
(define-constant DISPUTE-RESOLUTION-TIME u144) ;; ~24 hours in blocks (assuming 10-minute block times)

;; Data vars for system state
(define-data-var protocol-treasury uint u0)
(define-data-var escrow-nonce uint u0)
(define-data-var dispute-nonce uint u0)
(define-data-var total-completed-rides uint u0)
(define-data-var total-disputed-rides uint u0)

;; Data maps

;; Escrow records for payments
(define-map escrows
  { escrow-id: uint }
  {
    ride-id: uint,
    passenger: principal,
    driver: principal,
    amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    released-at: (optional uint)
  }
)

;; Ride to escrow mapping
(define-map ride-escrows
  { ride-id: uint }
  { escrow-id: uint }
)

;; Driver ratings
(define-map driver-ratings
  { ride-id: uint }
  {
    driver: principal,
    passenger: principal,
    rating: uint,
    comment: (optional (string-ascii 100)),
    timestamp: uint
  }
)

;; Passenger ratings
(define-map passenger-ratings
  { ride-id: uint }
  {
    passenger: principal,
    driver: principal,
    rating: uint,
    comment: (optional (string-ascii 100)),
    timestamp: uint
  }
)

;; Dispute records
(define-map disputes
  { dispute-id: uint }
  {
    escrow-id: uint,
    ride-id: uint,
    initiated-by: principal,
    reason: (string-ascii 100),
    status: (string-ascii 20),
    created-at: uint,
    resolved-at: (optional uint),
    resolution-type: (optional (string-ascii 20)),
    arbitrator: (optional principal)
  }
)

;; Dispute votes by community members
(define-map dispute-votes
  { dispute-id: uint, voter: principal }
  {
    vote: (string-ascii 20),
    weight: uint,
    timestamp: uint
  }
)

;; Public functions

;; Create an escrow payment for a ride
(define-public (create-escrow (ride-id uint) (driver principal) (amount uint))
  (let
    (
      (caller tx-sender)
      (escrow-id (var-get escrow-nonce))
    )
    ;; Check if the passenger has enough funds
    (asserts! (>= (stx-get-balance caller) amount) ERR-INSUFFICIENT-FUNDS)
    ;; Transfer STX to contract escrow
    (unwrap! (stx-transfer? amount caller (as-contract tx-sender)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Create escrow record
    (map-set escrows
      { escrow-id: escrow-id }
      {
        ride-id: ride-id,
        passenger: caller,
        driver: driver,
        amount: amount,
        status: "ACTIVE",
        created-at: burn-block-height,
        released-at: none
      }
    )
    
    ;; Map ride to escrow
    (map-set ride-escrows
      { ride-id: ride-id }
      { escrow-id: escrow-id }
    )
    
    ;; Increment escrow nonce
    (var-set escrow-nonce (+ escrow-id u1))
    
    (ok escrow-id)
  )
)

;; Release escrow payment to driver after ride completion
(define-public (release-payment (ride-id uint))
  (let
    (
      (caller tx-sender)
      (escrow-id-map (unwrap! (map-get? ride-escrows { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (escrow-id (get escrow-id escrow-id-map))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    ;; Check that the caller is the passenger
    (asserts! (is-eq caller (get passenger escrow)) ERR-NOT-AUTHORIZED)
    
    ;; Check that the escrow is still active
    (asserts! (is-eq (get status escrow) "ACTIVE") ERR-ALREADY-PAID)
    
    ;; Calculate protocol fee
    (let
      (
        (amount (get amount escrow))
        (protocol-fee (/ (* amount PROTOCOL-FEE-PERCENT) u100))
        (driver-payment (- amount protocol-fee))
        (driver (get driver escrow))
      )
      ;; Update escrow status
      (map-set escrows
        { escrow-id: escrow-id }
        (merge escrow { 
          status: "RELEASED", 
          released-at: (some burn-block-height)
        })
      )
      
      ;; Transfer funds to driver
      (as-contract (unwrap! (stx-transfer? driver-payment tx-sender driver) ERR-INSUFFICIENT-FUNDS))
      
      ;; Add protocol fee to treasury
      (var-set protocol-treasury (+ (var-get protocol-treasury) protocol-fee))
      
      ;; Increment total completed rides
      (var-set total-completed-rides (+ (var-get total-completed-rides) u1))
      
      (ok true)
    )
  )
)

;; Automatic release of payment after a timeout (e.g., if passenger doesn't respond)
(define-public (auto-release-payment (ride-id uint))
  (let
    (
      (escrow-id-map (unwrap! (map-get? ride-escrows { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (escrow-id (get escrow-id escrow-id-map))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    ;; Check that the escrow is still active
    (asserts! (is-eq (get status escrow) "ACTIVE") ERR-ALREADY-PAID)
    
    ;; Check that enough time has passed (24 hours)
    (asserts! (>= burn-block-height (+ (get created-at escrow) DISPUTE-RESOLUTION-TIME)) ERR-NOT-AUTHORIZED)
    
    ;; Calculate protocol fee
    (let
      (
        (amount (get amount escrow))
        (protocol-fee (/ (* amount PROTOCOL-FEE-PERCENT) u100))
        (driver-payment (- amount protocol-fee))
        (driver (get driver escrow))
      )
      ;; Update escrow status
      (map-set escrows
        { escrow-id: escrow-id }
        (merge escrow { 
          status: "AUTO-REL",
          released-at: (some burn-block-height)
        })
      )
      
      ;; Transfer funds to driver
      (as-contract (unwrap! (stx-transfer? driver-payment tx-sender driver) ERR-INSUFFICIENT-FUNDS))
      
      ;; Add protocol fee to treasury
      (var-set protocol-treasury (+ (var-get protocol-treasury) protocol-fee))
      
      ;; Increment total completed rides
      (var-set total-completed-rides (+ (var-get total-completed-rides) u1))
      
      (ok true)
    )
  )
)

;; Rate a driver after ride completion
(define-public (rate-driver (ride-id uint) (rating uint) (comment (optional (string-ascii 100))))
  (let
    (
      (caller tx-sender)
      (escrow-id-map (unwrap! (map-get? ride-escrows { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (escrow-id (get escrow-id escrow-id-map))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    ;; Check that caller is the passenger
    (asserts! (is-eq caller (get passenger escrow)) ERR-NOT-AUTHORIZED)
    
    ;; Check that the rating is within valid range
    (asserts! (and (>= rating RATING-MIN) (<= rating RATING-MAX)) ERR-INVALID-RATING)
    
    ;; Check that driver has not been rated for this ride yet
    (asserts! (is-none (map-get? driver-ratings { ride-id: ride-id })) ERR-ALREADY-RATED)
    
    ;; Record the rating
    (map-set driver-ratings
      { ride-id: ride-id }
      {
        driver: (get driver escrow),
        passenger: caller,
        rating: rating,
        comment: comment,
        timestamp: burn-block-height
      }
    )
    
;; Store the driver rating without cross-contract calls
    ;; Note: In a real implementation, we would update the driver's aggregate rating in the ride-matching-coordinator contract
    (let
      (
        (driver-principal (get driver escrow))
      )
      
      (ok true)
    )
  )
)

;; Rate a passenger after ride completion
(define-public (rate-passenger (ride-id uint) (rating uint) (comment (optional (string-ascii 100))))
  (let
    (
      (caller tx-sender)
      (escrow-id-map (unwrap! (map-get? ride-escrows { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (escrow-id (get escrow-id escrow-id-map))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    ;; Check that caller is the driver
    (asserts! (is-eq caller (get driver escrow)) ERR-NOT-AUTHORIZED)
    
    ;; Check that the rating is within valid range
    (asserts! (and (>= rating RATING-MIN) (<= rating RATING-MAX)) ERR-INVALID-RATING)
    
    ;; Check that passenger has not been rated for this ride yet
    (asserts! (is-none (map-get? passenger-ratings { ride-id: ride-id })) ERR-ALREADY-RATED)
    
    ;; Record the rating
    (map-set passenger-ratings
      { ride-id: ride-id }
      {
        passenger: (get passenger escrow),
        driver: caller,
        rating: rating,
        comment: comment,
        timestamp: burn-block-height
      }
    )
    
;; Store the passenger rating without cross-contract calls
    ;; Note: In a real implementation, we would update the passenger's aggregate rating in the ride-matching-coordinator contract
    (let
      (
        (passenger-principal (get passenger escrow))
      )
      
      (ok true)
    )
  )
)

;; Initiate a dispute for a ride
(define-public (initiate-dispute (ride-id uint) (reason (string-ascii 100)))
  (let
    (
      (caller tx-sender)
      (escrow-id-map (unwrap! (map-get? ride-escrows { ride-id: ride-id }) ERR-RIDE-NOT-FOUND))
      (escrow-id (get escrow-id escrow-id-map))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (dispute-id (var-get dispute-nonce))
    )
    ;; Check that caller is either passenger or driver
    (asserts! (or (is-eq caller (get passenger escrow)) (is-eq caller (get driver escrow))) ERR-NOT-AUTHORIZED)
    
    ;; Check that the escrow is still active
    (asserts! (is-eq (get status escrow) "ACTIVE") ERR-ALREADY-PAID)
    
    ;; Create dispute record
    (map-set disputes
      { dispute-id: dispute-id }
      {
        escrow-id: escrow-id,
        ride-id: ride-id,
        initiated-by: caller,
        reason: reason,
        status: "OPEN",
        created-at: burn-block-height,
        resolved-at: none,
        resolution-type: none,
        arbitrator: none
      }
    )
    
    ;; Update escrow status
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: "DISPUTED" })
    )
    
    ;; Increment dispute nonce
    (var-set dispute-nonce (+ dispute-id u1))
    
    ;; Increment total disputed rides
    (var-set total-disputed-rides (+ (var-get total-disputed-rides) u1))
    
    (ok dispute-id)
  )
)

;; Vote on a dispute resolution (for decentralized arbitration)
(define-public (vote-on-dispute (dispute-id uint) (vote (string-ascii 20)) (weight uint))
  (let
    (
      (caller tx-sender)
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-DISPUTE-NOT-FOUND))
    )
    ;; Check that the dispute is still open
    (asserts! (is-eq (get status dispute) "OPEN") ERR-DISPUTE-ALREADY-RESOLVED)
    
    ;; Record the vote
    (map-set dispute-votes
      { dispute-id: dispute-id, voter: caller }
      {
        vote: vote,
        weight: weight,
        timestamp: burn-block-height
      }
    )
    
    (ok true)
  )
)

;; Resolve a dispute with arbitrator decision
(define-public (resolve-dispute (dispute-id uint) (resolution-type (string-ascii 20)))
  (let
    (
      (caller tx-sender)
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-DISPUTE-NOT-FOUND))
    )
    ;; Check that the dispute is still open
    (asserts! (is-eq (get status dispute) "OPEN") ERR-DISPUTE-ALREADY-RESOLVED)
    
    ;; In a real implementation, would check that caller is authorized arbitrator
    
    ;; Get the escrow information
    (let
      (
        (escrow-id (get escrow-id dispute))
        (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      )
      ;; Update dispute record
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute {
          status: "RESOLVED",
          resolved-at: (some burn-block-height),
          resolution-type: (some resolution-type),
          arbitrator: (some caller)
        })
      )
      
      ;; Handle funds based on resolution
      (if (is-eq resolution-type "REFUND")
        ;; Refund to passenger
        (begin
          (map-set escrows
            { escrow-id: escrow-id }
            (merge escrow { 
              status: "REFUNDED", 
              released-at: (some burn-block-height)
            })
          )
          (as-contract (unwrap! (stx-transfer? (get amount escrow) tx-sender (get passenger escrow)) ERR-INSUFFICIENT-FUNDS))
          (ok true)
        )
        ;; Pay driver
        (begin
          (let
            (
              (amount (get amount escrow))
              (protocol-fee (/ (* amount PROTOCOL-FEE-PERCENT) u100))
              (driver-payment (- amount protocol-fee))
            )
            (map-set escrows
              { escrow-id: escrow-id }
              (merge escrow { 
                status: "REL_ARBIT",
                released-at: (some burn-block-height)
              })
            )
            (as-contract (unwrap! (stx-transfer? driver-payment tx-sender (get driver escrow)) ERR-INSUFFICIENT-FUNDS))
            (var-set protocol-treasury (+ (var-get protocol-treasury) protocol-fee))
            (ok true)
          )
        )
      )
    )
  )
)

;; Read only functions

;; Get escrow details
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

;; Get escrow for a ride
(define-read-only (get-ride-escrow (ride-id uint))
  (map-get? ride-escrows { ride-id: ride-id })
)

;; Get driver rating for a specific ride
(define-read-only (get-driver-rating (ride-id uint))
  (map-get? driver-ratings { ride-id: ride-id })
)

;; Get passenger rating for a specific ride
(define-read-only (get-passenger-rating (ride-id uint))
  (map-get? passenger-ratings { ride-id: ride-id })
)

;; Get dispute details
(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

;; Get dispute vote
(define-read-only (get-dispute-vote (dispute-id uint) (voter principal))
  (map-get? dispute-votes { dispute-id: dispute-id, voter: voter })
)

;; Get protocol treasury amount
(define-read-only (get-protocol-treasury)
  (var-get protocol-treasury)
)

;; Private functions

;; Calculate average rating from total rating and count
(define-private (calculate-average-rating (total uint) (count uint))
  (if (is-eq count u0)
    u0
    (/ total count)
  )
)

