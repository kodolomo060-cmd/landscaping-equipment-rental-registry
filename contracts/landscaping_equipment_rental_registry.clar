;; title: landscaping_equipment_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Landscaping Equipment Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-RENTAL-ACTIVE u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-equipment-id uint u1)
(define-data-var next-rental-id uint u1)

(define-map equipment
  { id: uint }
  {
    name: (string-ascii 64),
    category: (string-ascii 32),
    owner: principal,
    daily-rate: uint,
    available: bool,
    created-at: uint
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
    status: (string-ascii 16)
  }
)

(define-map equipment-rentals
  { equipment-id: uint }
  { active-rental-id: uint }
)

(define-read-only (get-equipment (id uint))
  (map-get? equipment { id: id })
)

(define-read-only (get-rental (id uint))
  (map-get? rentals { id: id })
)

(define-read-only (get-equipment-status (equipment-id uint))
  (match (map-get? equipment { id: equipment-id })
    equipment-data (ok (get available equipment-data))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-equipment
  (name (string-ascii 64))
  (category (string-ascii 32))
  (daily-rate uint)
)
  (let (
    (equipment-id (var-get next-equipment-id))
  )
    (asserts! (> daily-rate u0) (err ERR-INVALID-AMOUNT))
    (map-set equipment
      { id: equipment-id }
      {
        name: name,
        category: category,
        owner: tx-sender,
        daily-rate: daily-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (create-rental
  (equipment-id uint)
  (duration-blocks uint)
)
  (let (
    (equip (unwrap! (map-get? equipment { id: equipment-id }) (err ERR-NOT-FOUND)))
    (rental-id (var-get next-rental-id))
    (total-cost (* (get daily-rate equip) duration-blocks))
  )
    (asserts! (get available equip) (err ERR-RENTAL-ACTIVE))
    (asserts! (is-none (map-get? equipment-rentals { equipment-id: equipment-id })) (err ERR-RENTAL-ACTIVE))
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
    (map-set equipment-rentals
      { equipment-id: equipment-id }
      { active-rental-id: rental-id }
    )
    (map-set equipment
      { id: equipment-id }
      (merge equip { available: false })
    )
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (complete-rental (rental-id uint))
  (let (
    (rental (unwrap! (map-get? rentals { id: rental-id }) (err ERR-NOT-FOUND)))
    (equip (unwrap! (map-get? equipment { id: (get equipment-id rental) }) (err ERR-NOT-FOUND)))
  )
    (asserts! (or (is-eq tx-sender (get owner equip)) (is-eq tx-sender (get renter rental))) (err ERR-UNAUTHORIZED))
    (map-set rentals
      { id: rental-id }
      (merge rental { status: "completed" })
    )
    (map-delete equipment-rentals { equipment-id: (get equipment-id rental) })
    (map-set equipment
      { id: (get equipment-id rental) }
      (merge equip { available: true })
    )
    (ok true)
  )
)

(define-public (update-daily-rate (equipment-id uint) (new-rate uint))
  (let (
    (equip (unwrap! (map-get? equipment { id: equipment-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get owner equip)) (err ERR-UNAUTHORIZED))
    (asserts! (> new-rate u0) (err ERR-INVALID-AMOUNT))
    (map-set equipment
      { id: equipment-id }
      (merge equip { daily-rate: new-rate })
    )
    (ok true)
  )
)
