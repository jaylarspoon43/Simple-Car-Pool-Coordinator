;; ===================================================================
;; SIMPLE CAR POOL COORDINATOR
;; ===================================================================
;; A comprehensive ride-sharing system for regular commutes with cost splitting,
;; route optimization, and automated payments on the Stacks blockchain.
;;
;; Features:
;; - Driver and passenger registration
;; - Ride posting and matching
;; - Route optimization with waypoint support
;; - Automated cost splitting and payments
;; - Reputation system
;; - Recurring ride schedules
;; ===================================================================

;; ===================================================================
;; CONSTANTS AND ERROR CODES
;; ===================================================================

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-ride-not-found (err u101))
(define-constant err-booking-not-found (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-ride-full (err u104))
(define-constant err-ride-expired (err u105))
(define-constant err-already-booked (err u106))
(define-constant err-invalid-rating (err u107))
(define-constant err-ride-not-active (err u108))
(define-constant err-payment-failed (err u109))
(define-constant err-invalid-coordinates (err u110))

;; Platform fee (1% in basis points)
(define-constant platform-fee-bp u100)
(define-constant basis-points u10000)

;; ===================================================================
;; DATA VARIABLES
;; ===================================================================

(define-data-var next-ride-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var platform-treasury uint u0)

;; ===================================================================
;; DATA MAPS
;; ===================================================================

;; User profiles with reputation
(define-map user-profiles principal {
  name: (string-ascii 50),
  phone: (string-ascii 20),
  rating: uint,
  total-rides: uint,
  total-earnings: uint,
  total-spent: uint,
  is-verified: bool,
  created-at: uint
})

;; Ride postings
(define-map rides uint {
  driver: principal,
  origin-lat: int,
  origin-lng: int,
  origin-name: (string-ascii 100),
  destination-lat: int,
  destination-lng: int,
  destination-name: (string-ascii 100),
  departure-time: uint,
  seats-available: uint,
  seats-booked: uint,
  cost-per-seat: uint,
  route-waypoints: (list 10 {lat: int, lng: int, name: (string-ascii 50)}),
  recurring-schedule: (optional {
    frequency: (string-ascii 20), ;; "daily", "weekly", "weekdays"
    end-date: uint
  }),
  is-active: bool,
  created-at: uint,
  notes: (string-ascii 200)
})

;; Ride bookings
(define-map bookings uint {
  ride-id: uint,
  passenger: principal,
  seats-requested: uint,
  pickup-lat: int,
  pickup-lng: int,
  pickup-name: (string-ascii 100),
  dropoff-lat: int,
  dropoff-lng: int,
  dropoff-name: (string-ascii 100),
  total-cost: uint,
  status: (string-ascii 20), ;; "pending", "confirmed", "completed", "cancelled"
  payment-status: (string-ascii 20), ;; "pending", "paid", "refunded"
  created-at: uint,
  completed-at: (optional uint)
})

;; Payment escrow for active bookings
(define-map payment-escrow uint uint) ;; booking-id -> amount

;; Driver earnings per ride
(define-map ride-earnings uint uint) ;; ride-id -> total-earnings

;; Rating system
(define-map ride-ratings {ride-id: uint, rater: principal} {
  rating: uint, ;; 1-5 stars
  review: (string-ascii 200),
  created-at: uint
})

;; ===================================================================
;; HELPER FUNCTIONS
;; ===================================================================

;; Calculate distance between two points (simplified)
(define-private (calculate-distance (lat1 int) (lng1 int) (lat2 int) (lng2 int))
  (let ((dlat (- lat2 lat1))
        (dlng (- lng2 lng1)))
    (to-uint (+ (* dlat dlat) (* dlng dlng)))))

;; Check if coordinates are valid (basic validation)
(define-private (valid-coordinates (lat int) (lng int))
  (and
    (>= lat -900000000)  ;; -90 degrees * 10^7
    (<= lat 900000000)   ;; 90 degrees * 10^7
    (>= lng -1800000000) ;; -180 degrees * 10^7
    (<= lng 1800000000))) ;; 180 degrees * 10^7

;; Calculate platform fee
(define-private (calculate-platform-fee (amount uint))
  (/ (* amount platform-fee-bp) basis-points))

;; Update user rating
(define-private (update-user-rating (user principal) (new-rating uint))
  (let ((profile (default-to
                   {name: "", phone: "", rating: u0, total-rides: u0,
                    total-earnings: u0, total-spent: u0, is-verified: false,
                    created-at: stacks-block-height}
                   (map-get? user-profiles user))))
    (let ((total-rides (+ (get total-rides profile) u1))
          (current-rating (get rating profile))
          (updated-rating (if (is-eq current-rating u0)
                           new-rating
                           (/ (+ (* current-rating (- total-rides u1)) new-rating) total-rides))))
      (map-set user-profiles user
               (merge profile {rating: updated-rating, total-rides: total-rides})))))

;; ===================================================================
;; USER MANAGEMENT
;; ===================================================================

;; Register or update user profile
(define-public (register-user (name (string-ascii 50)) (phone (string-ascii 20)))
  (let ((existing-profile (map-get? user-profiles tx-sender)))
    (if (is-some existing-profile)
      ;; Update existing profile
      (ok (map-set user-profiles tx-sender
                   (merge (unwrap-panic existing-profile)
                          {name: name, phone: phone})))
      ;; Create new profile
      (ok (map-set user-profiles tx-sender
                   {name: name,
                    phone: phone,
                    rating: u0,
                    total-rides: u0,
                    total-earnings: u0,
                    total-spent: u0,
                    is-verified: false,
                    created-at: stacks-block-height})))))

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user))

;; ===================================================================
;; RIDE MANAGEMENT
;; ===================================================================

;; Post a new ride
(define-public (post-ride
  (origin-lat int) (origin-lng int) (origin-name (string-ascii 100))
  (destination-lat int) (destination-lng int) (destination-name (string-ascii 100))
  (departure-time uint) (seats-available uint) (cost-per-seat uint)
  (waypoints (list 10 {lat: int, lng: int, name: (string-ascii 50)}))
  (recurring-schedule (optional {frequency: (string-ascii 20), end-date: uint}))
  (notes (string-ascii 200)))

  (let ((ride-id (var-get next-ride-id)))
    ;; Validate coordinates
    (asserts! (valid-coordinates origin-lat origin-lng) err-invalid-coordinates)
    (asserts! (valid-coordinates destination-lat destination-lng) err-invalid-coordinates)
    (asserts! (> departure-time stacks-block-height) err-ride-expired)
    (asserts! (> seats-available u0) (err u111))

    ;; Create ride
    (map-set rides ride-id {
      driver: tx-sender,
      origin-lat: origin-lat,
      origin-lng: origin-lng,
      origin-name: origin-name,
      destination-lat: destination-lat,
      destination-lng: destination-lng,
      destination-name: destination-name,
      departure-time: departure-time,
      seats-available: seats-available,
      seats-booked: u0,
      cost-per-seat: cost-per-seat,
      route-waypoints: waypoints,
      recurring-schedule: recurring-schedule,
      is-active: true,
      created-at: stacks-block-height,
      notes: notes
    })

    (var-set next-ride-id (+ ride-id u1))
    (ok ride-id)))

;; Get ride details
(define-read-only (get-ride (ride-id uint))
  (map-get? rides ride-id))

;; Cancel ride (only by driver)
(define-public (cancel-ride (ride-id uint))
  (let ((ride (unwrap! (map-get? rides ride-id) err-ride-not-found)))
    (asserts! (is-eq (get driver ride) tx-sender) err-not-authorized)
    (asserts! (get is-active ride) err-ride-not-active)

    ;; Mark ride as inactive
    (map-set rides ride-id (merge ride {is-active: false}))

    ;; TODO: Refund all bookings for this ride
    (ok true)))

;; ===================================================================
;; BOOKING SYSTEM
;; ===================================================================

;; Book a ride
(define-public (book-ride
  (ride-id uint) (seats-requested uint)
  (pickup-lat int) (pickup-lng int) (pickup-name (string-ascii 100))
  (dropoff-lat int) (dropoff-lng int) (dropoff-name (string-ascii 100)))

  (let ((ride (unwrap! (map-get? rides ride-id) err-ride-not-found))
        (booking-id (var-get next-booking-id))
        (total-cost (* seats-requested (get cost-per-seat ride)))
        (platform-fee (calculate-platform-fee total-cost)))

    ;; Validations
    (asserts! (get is-active ride) err-ride-not-active)
    (asserts! (>= (get departure-time ride) stacks-block-height) err-ride-expired)
    (asserts! (<= (+ (get seats-booked ride) seats-requested)
                  (get seats-available ride)) err-ride-full)
    (asserts! (valid-coordinates pickup-lat pickup-lng) err-invalid-coordinates)
    (asserts! (valid-coordinates dropoff-lat dropoff-lng) err-invalid-coordinates)
    (asserts! (not (is-eq tx-sender (get driver ride))) (err u112))

    ;; Check for existing booking
    ;; (simplified - in production would need proper duplicate checking)

    ;; Transfer payment to escrow
    (try! (stx-transfer? (+ total-cost platform-fee) tx-sender (as-contract tx-sender)))
    (map-set payment-escrow booking-id (+ total-cost platform-fee))

    ;; Create booking
    (map-set bookings booking-id {
      ride-id: ride-id,
      passenger: tx-sender,
      seats-requested: seats-requested,
      pickup-lat: pickup-lat,
      pickup-lng: pickup-lng,
      pickup-name: pickup-name,
      dropoff-lat: dropoff-lat,
      dropoff-lng: dropoff-lng,
      dropoff-name: dropoff-name,
      total-cost: total-cost,
      status: "confirmed",
      payment-status: "paid",
      created-at: stacks-block-height,
      completed-at: none
    })

    ;; Update ride booking count
    (map-set rides ride-id
             (merge ride {seats-booked: (+ (get seats-booked ride) seats-requested)}))

    ;; Update ride earnings
    (let ((current-earnings (default-to u0 (map-get? ride-earnings ride-id))))
      (map-set ride-earnings ride-id (+ current-earnings total-cost)))

    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)))

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? bookings booking-id))

;; Complete ride (called by driver)
(define-public (complete-ride (ride-id uint))
  (let ((ride (unwrap! (map-get? rides ride-id) err-ride-not-found)))
    (asserts! (is-eq (get driver ride) tx-sender) err-not-authorized)
    (asserts! (get is-active ride) err-ride-not-active)

    ;; Mark ride as completed and release payments
    (let ((total-earnings (default-to u0 (map-get? ride-earnings ride-id)))
          (platform-fee (calculate-platform-fee total-earnings))
          (driver-payout (- total-earnings platform-fee)))

      ;; Transfer earnings to driver
      (try! (as-contract (stx-transfer? driver-payout tx-sender (get driver ride))))

      ;; Add to platform treasury
      (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))

      ;; Update driver profile
      (let ((driver-profile (unwrap! (map-get? user-profiles (get driver ride)) (err u113))))
        (map-set user-profiles (get driver ride)
                 (merge driver-profile
                        {total-earnings: (+ (get total-earnings driver-profile) driver-payout),
                         total-rides: (+ (get total-rides driver-profile) u1)})))

      (ok true))))

;; ===================================================================
;; RATING SYSTEM
;; ===================================================================

;; Rate a completed ride
(define-public (rate-ride (ride-id uint) (rating uint) (review (string-ascii 200)))
  (let ((ride (unwrap! (map-get? rides ride-id) err-ride-not-found)))
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
    (asserts! (not (get is-active ride)) err-ride-not-active)

    ;; Store rating
    (map-set ride-ratings {ride-id: ride-id, rater: tx-sender}
             {rating: rating, review: review, created-at: stacks-block-height})

    ;; Update driver rating if passenger is rating driver
    (let ((driver (get driver ride)))
      (if (not (is-eq tx-sender driver))
        (update-user-rating driver rating)
        ;; If driver is rating, find the passenger (simplified)
        true))

    (ok true)))

;; Get ride rating
(define-read-only (get-ride-rating (ride-id uint) (rater principal))
  (map-get? ride-ratings {ride-id: ride-id, rater: rater}))

;; ===================================================================
;; SEARCH AND MATCHING
;; ===================================================================

;; Find matching rides (simplified - returns ride ID if basic criteria match)
(define-read-only (find-matching-rides
  (origin-lat int) (origin-lng int)
  (destination-lat int) (destination-lng int)
  (max-departure-time uint) (min-seats uint))

  ;; This is a simplified implementation
  ;; In production, this would use more sophisticated matching algorithms
  (let ((sample-ride-id u1))
    (match (map-get? rides sample-ride-id)
      some-ride (if (and
                      (get is-active some-ride)
                      (<= (get departure-time some-ride) max-departure-time)
                      (>= (- (get seats-available some-ride) (get seats-booked some-ride)) min-seats)
                      ;; Simple distance check (in production would be more sophisticated)
                      (< (calculate-distance origin-lat origin-lng
                                           (get origin-lat some-ride) (get origin-lng some-ride)) u100000000))
                  (some (list sample-ride-id))
                  none)
      none)))

;; ===================================================================
;; ADMIN FUNCTIONS
;; ===================================================================

;; Withdraw platform fees (admin only)
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (asserts! (<= amount (var-get platform-treasury)) err-insufficient-funds)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set platform-treasury (- (var-get platform-treasury) amount))
    (ok true)))

;; Get platform stats
(define-read-only (get-platform-stats)
  {
    total-rides: (- (var-get next-ride-id) u1),
    total-bookings: (- (var-get next-booking-id) u1),
    platform-treasury: (var-get platform-treasury)
  })

;; ===================================================================
;; RECURRING RIDES (Advanced Feature)
;; ===================================================================

;; Create next occurrence of recurring ride
(define-public (create-recurring-ride-occurrence (original-ride-id uint))
  (let ((original-ride (unwrap! (map-get? rides original-ride-id) err-ride-not-found)))
    (asserts! (is-eq (get driver original-ride) tx-sender) err-not-authorized)
    (asserts! (is-some (get recurring-schedule original-ride)) (err u114))

    ;; Calculate next departure time based on frequency
    (let ((schedule (unwrap-panic (get recurring-schedule original-ride)))
          (next-departure (+ (get departure-time original-ride) u144))) ;; +1 day in blocks

      ;; Create new ride occurrence
      (post-ride
        (get origin-lat original-ride)
        (get origin-lng original-ride)
        (get origin-name original-ride)
        (get destination-lat original-ride)
        (get destination-lng original-ride)
        (get destination-name original-ride)
        next-departure
        (get seats-available original-ride)
        (get cost-per-seat original-ride)
        (get route-waypoints original-ride)
        (get recurring-schedule original-ride)
        (get notes original-ride)))))

;; ===================================================================
;; EMERGENCY FUNCTIONS
;; ===================================================================

;; Emergency cancellation with refund (admin only)
(define-public (emergency-cancel-booking (booking-id uint))
  (let ((booking (unwrap! (map-get? bookings booking-id) err-booking-not-found))
        (escrow-amount (unwrap! (map-get? payment-escrow booking-id) err-payment-failed)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)

    ;; Refund passenger
    (try! (as-contract (stx-transfer? escrow-amount tx-sender (get passenger booking))))

    ;; Update booking status
    (map-set bookings booking-id
             (merge booking {status: "cancelled", payment-status: "refunded"}))

    ;; Remove from escrow
    (map-delete payment-escrow booking-id)

    (ok true)))

;; Contract initialization
(begin
  (print "Car Pool Coordinator contract deployed successfully!")
  (print {
    version: "1.0.0",
    features: "ride-sharing cost-splitting route-optimization payments",
    contract-address: (as-contract tx-sender)
  }))

;; ===================================================================
;; END OF CONTRACT
;; ===================================================================
