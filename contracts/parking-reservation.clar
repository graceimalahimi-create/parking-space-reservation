;; Parking Space Reservation Contract
;; Urban parking solution with space availability, reservation management, and payment processing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-space (err u101))
(define-constant err-space-occupied (err u102))
(define-constant err-space-not-reserved (err u103))
(define-constant err-insufficient-payment (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-time (err u106))
(define-constant err-reservation-expired (err u107))

;; Data Variables
(define-data-var next-space-id uint u1)
(define-data-var next-reservation-id uint u1)
(define-data-var base-price uint u1000000) ;; 1 STX in micro-STX

;; Data Maps
(define-map parking-spaces
  { space-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    is-available: bool,
    hourly-rate: uint,
    current-reservation: (optional uint)
  }
)

(define-map reservations
  { reservation-id: uint }
  {
    space-id: uint,
    renter: principal,
    start-time: uint,
    end-time: uint,
    total-cost: uint,
    is-active: bool,
    payment-confirmed: bool
  }
)

(define-map user-reservations
  { user: principal }
  { reservation-ids: (list 50 uint) }
)

(define-map space-earnings
  { space-id: uint }
  { total-earned: uint }
)

;; Private Functions
(define-private (calculate-cost (hourly-rate uint) (start-time uint) (end-time uint))
  (let ((duration-hours (/ (- end-time start-time) u3600)))
    (* hourly-rate duration-hours))
)

(define-private (is-space-available-at-time (space-id uint) (start-time uint) (end-time uint))
  (match (map-get? parking-spaces { space-id: space-id })
    space-data
    (if (get is-available space-data)
      (match (get current-reservation space-data)
        current-res-id
        (match (map-get? reservations { reservation-id: current-res-id })
          current-res
          (if (get is-active current-res)
            (or (>= start-time (get end-time current-res))
                (<= end-time (get start-time current-res)))
            true)
          true)
        true)
      false)
    false)
)

;; Public Functions - Space Management
(define-public (add-parking-space (location (string-ascii 100)) (hourly-rate uint))
  (let ((space-id (var-get next-space-id)))
    (map-set parking-spaces
      { space-id: space-id }
      {
        owner: tx-sender,
        location: location,
        is-available: true,
        hourly-rate: hourly-rate,
        current-reservation: none
      }
    )
    (map-set space-earnings { space-id: space-id } { total-earned: u0 })
    (var-set next-space-id (+ space-id u1))
    (ok space-id)
  )
)

(define-public (update-space-availability (space-id uint) (available bool))
  (match (map-get? parking-spaces { space-id: space-id })
    space-data
    (if (is-eq (get owner space-data) tx-sender)
      (begin
        (map-set parking-spaces
          { space-id: space-id }
          (merge space-data { is-available: available })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-invalid-space
  )
)

(define-public (update-hourly-rate (space-id uint) (new-rate uint))
  (match (map-get? parking-spaces { space-id: space-id })
    space-data
    (if (is-eq (get owner space-data) tx-sender)
      (begin
        (map-set parking-spaces
          { space-id: space-id }
          (merge space-data { hourly-rate: new-rate })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-invalid-space
  )
)

;; Public Functions - Reservation Management
(define-public (make-reservation (space-id uint) (start-time uint) (end-time uint))
  (let (
    (reservation-id (var-get next-reservation-id))
  )
    (asserts! (> end-time start-time) err-invalid-time)
    (asserts! (is-space-available-at-time space-id start-time end-time) err-space-occupied)
    
    (match (map-get? parking-spaces { space-id: space-id })
      space-data
      (let (
        (total-cost (calculate-cost (get hourly-rate space-data) start-time end-time))
      )
        (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
        
        (map-set reservations
          { reservation-id: reservation-id }
          {
            space-id: space-id,
            renter: tx-sender,
            start-time: start-time,
            end-time: end-time,
            total-cost: total-cost,
            is-active: true,
            payment-confirmed: true
          }
        )
        
        (map-set parking-spaces
          { space-id: space-id }
          (merge space-data { current-reservation: (some reservation-id) })
        )
        
        ;; Update user reservations
        (match (map-get? user-reservations { user: tx-sender })
          user-res
          (map-set user-reservations
            { user: tx-sender }
            { reservation-ids: (unwrap! (as-max-len? (append (get reservation-ids user-res) reservation-id) u50) err-invalid-space) }
          )
          (map-set user-reservations
            { user: tx-sender }
            { reservation-ids: (list reservation-id) }
          )
        )
        
        (var-set next-reservation-id (+ reservation-id u1))
        (ok reservation-id)
      )
      err-invalid-space
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (match (map-get? reservations { reservation-id: reservation-id })
    reservation-data
    (if (is-eq (get renter reservation-data) tx-sender)
      (let (
        (refund-amount (/ (* (get total-cost reservation-data) u8) u10)) ;; 80% refund for cancellations
      )
        (map-set reservations
          { reservation-id: reservation-id }
          (merge reservation-data { is-active: false })
        )
        
        (map-set parking-spaces
          { space-id: (get space-id reservation-data) }
          (merge (unwrap-panic (map-get? parking-spaces { space-id: (get space-id reservation-data) }))
                 { current-reservation: none })
        )
        
        (if (> refund-amount u0)
          (try! (as-contract (stx-transfer? refund-amount tx-sender (get renter reservation-data))))
          true
        )
        
        (ok refund-amount)
      )
      err-unauthorized
    )
    err-space-not-reserved
  )
)

(define-public (complete-reservation (reservation-id uint))
  (match (map-get? reservations { reservation-id: reservation-id })
    reservation-data
    (let (
      (space-owner (get owner (unwrap-panic (map-get? parking-spaces { space-id: (get space-id reservation-data) }))))
    )
      (asserts! (get is-active reservation-data) err-space-not-reserved)
      
      ;; Transfer payment to space owner (minus 5% platform fee)
      (let (
        (owner-payment (/ (* (get total-cost reservation-data) u95) u100))
        (platform-fee (- (get total-cost reservation-data) owner-payment))
      )
        (try! (as-contract (stx-transfer? owner-payment tx-sender space-owner)))
        
        (map-set reservations
          { reservation-id: reservation-id }
          (merge reservation-data { is-active: false })
        )
        
        (map-set parking-spaces
          { space-id: (get space-id reservation-data) }
          (merge (unwrap-panic (map-get? parking-spaces { space-id: (get space-id reservation-data) }))
                 { current-reservation: none })
        )
        
        ;; Update space earnings
        (match (map-get? space-earnings { space-id: (get space-id reservation-data) })
          earnings-data
          (map-set space-earnings
            { space-id: (get space-id reservation-data) }
            { total-earned: (+ (get total-earned earnings-data) owner-payment) }
          )
          true
        )
        
        (ok owner-payment)
      )
    )
    err-space-not-reserved
  )
)

;; Read-only Functions
(define-read-only (get-parking-space (space-id uint))
  (map-get? parking-spaces { space-id: space-id })
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (get-user-reservations (user principal))
  (map-get? user-reservations { user: user })
)

(define-read-only (get-space-earnings (space-id uint))
  (map-get? space-earnings { space-id: space-id })
)

(define-read-only (get-next-space-id)
  (var-get next-space-id)
)

(define-read-only (get-next-reservation-id)
  (var-get next-reservation-id)
)

(define-read-only (check-space-availability (space-id uint) (start-time uint) (end-time uint))
  (is-space-available-at-time space-id start-time end-time)
)
