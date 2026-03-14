;; title: farm_market_stand_registry
;; version: 1.0.0
;; summary: Smart contract for Farm Market Stand Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-INPUT (err u400))

(define-data-var next-stand-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map stands
  { stand-id: uint }
  {
    owner: principal,
    farm-name: (string-ascii 100),
    location: (string-ascii 150),
    produce-types: (string-ascii 200),
    active: bool,
    registered-at: uint,
    rating: uint
  }
)

(define-map stand-owners
  { owner: principal }
  { stand-ids: (list 10 uint) }
)

(define-map stand-reviews
  { stand-id: uint }
  { total-reviews: uint, total-rating: uint }
)

(define-read-only (get-stand-by-id (stand-id uint))
  (map-get? stands { stand-id: stand-id })
)

(define-read-only (get-stand-rating (stand-id uint))
  (match (map-get? stand-reviews { stand-id: stand-id })
    review (ok { total-reviews: (get total-reviews review), total-rating: (get total-rating review) })
    ERR-NOT-FOUND
  )
)

(define-read-only (get-owner-stands (owner principal))
  (map-get? stand-owners { owner: owner })
)

(define-public (register-stand (farm-name (string-ascii 100)) (location (string-ascii 150)) (produce-types (string-ascii 200)))
  (let ((stand-id (var-get next-stand-id)))
    (map-set stands
      { stand-id: stand-id }
      {
        owner: tx-sender,
        farm-name: farm-name,
        location: location,
        produce-types: produce-types,
        active: true,
        registered-at: burn-block-height,
        rating: u0
      }
    )
    (map-set stand-reviews
      { stand-id: stand-id }
      { total-reviews: u0, total-rating: u0 }
    )
    (var-set next-stand-id (+ stand-id u1))
    (ok stand-id)
  )
)

(define-public (update-stand (stand-id uint) (farm-name (string-ascii 100)) (produce-types (string-ascii 200)))
  (let ((stand (map-get? stands { stand-id: stand-id })))
    (match stand
      existing-stand
      (if (is-eq tx-sender (get owner existing-stand))
        (ok (map-set stands
          { stand-id: stand-id }
          (merge existing-stand { farm-name: farm-name, produce-types: produce-types })
        ))
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (toggle-stand-active (stand-id uint) (active bool))
  (let ((stand (map-get? stands { stand-id: stand-id })))
    (match stand
      existing-stand
      (if (is-eq tx-sender (get owner existing-stand))
        (ok (map-set stands
          { stand-id: stand-id }
          (merge existing-stand { active: active })
        ))
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (add-review (stand-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
    ERR-INVALID-INPUT
    (let ((reviews (map-get? stand-reviews { stand-id: stand-id })))
      (match reviews
        review-data
        (ok (map-set stand-reviews
          { stand-id: stand-id }
          {
            total-reviews: (+ (get total-reviews review-data) u1),
            total-rating: (+ (get total-rating review-data) rating)
          }
        ))
        ERR-NOT-FOUND
      )
    )
  )
)
