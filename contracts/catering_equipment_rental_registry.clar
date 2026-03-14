;; title: catering_equipment_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Catering Equipment Rental Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-RENTAL-ACTIVE u410)

(define-data-var next-equipment-id uint u0)
(define-data-var next-rental-id uint u0)

(define-map equipment
  { id: uint }
  {
    name: (string-ascii 100),
    category: (string-ascii 50),
    daily-rate: uint,
    owner: principal,
    available: bool,
    registered-at: uint
  }
)

(define-map rentals
  { id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    status: (string-ascii 20)
  }
)

(define-map equipment-rentals
  { equipment-id: uint }
  { current-rental-id: (optional uint) }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { id: rental-id })
)

(define-read-only (is-equipment-available (equipment-id uint))
  (match (map-get? equipment { id: equipment-id })
    equipment-data (get available equipment-data)
    false
  )
)

(define-public (register-equipment (name (string-ascii 100)) (category (string-ascii 50)) (daily-rate uint))
  (let ((equipment-id (var-get next-equipment-id)))
    (asserts! (> daily-rate u0) (err ERR-INVALID-RENTAL))
    (map-set equipment
      { id: equipment-id }
      {
        name: name,
        category: category,
        daily-rate: daily-rate,
        owner: tx-sender,
        available: true,
        registered-at: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (create-rental (equipment-id uint) (duration-blocks uint))
  (let (
    (rental-id (var-get next-rental-id))
    (equipment-data (unwrap! (map-get? equipment { id: equipment-id }) (err ERR-NOT-FOUND)))
    (total-cost (* (get daily-rate equipment-data) duration-blocks))
  )
    (asserts! (get available equipment-data) (err ERR-ALREADY-RENTED))
    (map-set rentals
      { id: rental-id }
      {
        equipment-id: equipment-id,
        renter: tx-sender,
        start-block: burn-block-height,
        end-block: (+ burn-block-height duration-blocks),
        total-cost: total-cost,
        status: "active"
      }
    )
    (map-set equipment-rentals { equipment-id: equipment-id } { current-rental-id: (some rental-id) })
    (map-set equipment
      { id: equipment-id }
      (merge equipment-data { available: false })
    )
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (complete-rental (rental-id uint))
  (let ((rental (unwrap! (map-get? rentals { id: rental-id }) (err ERR-NOT-FOUND)))
        (current-equipment (unwrap! (map-get? equipment { id: (get equipment-id rental) }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq (get renter rental) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (is-eq (get status rental) "active") (err ERR-RENTAL-ACTIVE))
    (map-set rentals
      { id: rental-id }
      (merge rental { status: "completed" })
    )
    (map-set equipment
      { id: (get equipment-id rental) }
      (merge current-equipment { available: true })
    )
    (ok true)
  )
)

(define-public (update-equipment-rate (equipment-id uint) (new-rate uint))
  (let ((equipment-data (unwrap! (map-get? equipment { id: equipment-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq (get owner equipment-data) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (> new-rate u0) (err ERR-INVALID-RENTAL))
    (map-set equipment
      { id: equipment-id }
      (merge equipment-data { daily-rate: new-rate })
    )
    (ok true)
  )
)

(define-public (remove-equipment (equipment-id uint))
  (let ((equipment-data (unwrap! (map-get? equipment { id: equipment-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq (get owner equipment-data) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (get available equipment-data) (err ERR-RENTAL-ACTIVE))
    (map-delete equipment { id: equipment-id })
    (ok true)
  )
)
