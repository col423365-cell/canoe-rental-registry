;; title: canoe_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Canoe Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-canoe-id uint u0)
(define-data-var next-rental-id uint u0)

(define-map canoes
  { canoe-id: uint }
  { 
    owner: principal,
    name: (string-ascii 50),
    condition: (string-ascii 20),
    location: (string-ascii 100),
    created-at: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    canoe-id: uint,
    renter: principal,
    status: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    price-stx: uint
  }
)

(define-map canoe-availability
  { canoe-id: uint }
  { is-available: bool }
)

(define-read-only (get-canoe (canoe-id uint))
  (map-get? canoes { canoe-id: canoe-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (is-canoe-available (canoe-id uint))
  (default-to { is-available: false } (map-get? canoe-availability { canoe-id: canoe-id }))
)

(define-public (register-canoe (name (string-ascii 50)) (location (string-ascii 100)))
  (let ((new-id (var-get next-canoe-id)))
    (map-set canoes
      { canoe-id: new-id }
      {
        owner: tx-sender,
        name: name,
        condition: "excellent",
        location: location,
        created-at: burn-block-height
      }
    )
    (map-set canoe-availability { canoe-id: new-id } { is-available: true })
    (var-set next-canoe-id (+ new-id u1))
    (ok new-id)
  )
)

(define-public (rent-canoe (canoe-id uint) (rental-days uint) (price-stx uint))
  (let ((canoe (map-get? canoes { canoe-id: canoe-id })))
    (if (is-none canoe)
      (err ERR-NOT-FOUND)
      (let ((availability (default-to { is-available: false } (map-get? canoe-availability { canoe-id: canoe-id }))))
        (if (not (get is-available availability))
          (err ERR-INVALID-STATUS)
          (let ((rental-id (var-get next-rental-id)))
            (map-set rentals
              { rental-id: rental-id }
              {
                canoe-id: canoe-id,
                renter: tx-sender,
                status: "active",
                start-block: burn-block-height,
                end-block: (+ burn-block-height (* rental-days u144)),
                price-stx: price-stx
              }
            )
            (map-set canoe-availability { canoe-id: canoe-id } { is-available: false })
            (var-set next-rental-id (+ rental-id u1))
            (ok rental-id)
          )
        )
      )
    )
  )
)

(define-public (return-canoe (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (if (is-none rental)
      (err ERR-NOT-FOUND)
      (let ((rental-unwrapped (unwrap-panic rental)))
        (if (not (is-eq (get renter rental-unwrapped) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set rentals
              { rental-id: rental-id }
              (merge rental-unwrapped { status: "completed" })
            )
            (map-set canoe-availability { canoe-id: (get canoe-id rental-unwrapped) } { is-available: true })
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-canoe-condition (canoe-id uint) (condition (string-ascii 20)))
  (let ((canoe (map-get? canoes { canoe-id: canoe-id })))
    (if (is-none canoe)
      (err ERR-NOT-FOUND)
      (let ((canoe-unwrapped (unwrap-panic canoe)))
        (if (not (is-eq (get owner canoe-unwrapped) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set canoes
              { canoe-id: canoe-id }
              (merge canoe-unwrapped { condition: condition })
            )
            (ok true)
          )
        )
      )
    )
  )
)
