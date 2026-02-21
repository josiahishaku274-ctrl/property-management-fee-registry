;; title: property_management_fee_registry
;; version: 1.0.0
;; summary: Smart contract for Property Management Fee Registry

(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-FEE u400)
(define-constant ERR-PROPERTY-EXISTS u409)
(define-constant ERR-INVALID-PERCENTAGE u422)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-properties uint u0)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 100),
    fee-percentage: uint,
    annual-fee: uint,
    created-at: uint,
    active: bool
  }
)

(define-map fee-history
  { property-id: uint, timestamp: uint }
  {
    old-fee-percentage: uint,
    new-fee-percentage: uint,
    changed-by: principal
  }
)

(define-map property-managers
  { property-id: uint }
  {
    manager-address: principal,
    assigned-at: uint
  }
)

(define-public (register-property (property-id uint) (address (string-ascii 100)) (fee-percentage uint) (annual-fee uint))
  (let ((existing (map-get? properties { property-id: property-id })))
    (if (is-some existing)
      (err ERR-PROPERTY-EXISTS)
      (if (or (> fee-percentage u100) (< fee-percentage u0))
        (err ERR-INVALID-PERCENTAGE)
        (begin
          (map-set properties
            { property-id: property-id }
            {
              owner: tx-sender,
              address: address,
              fee-percentage: fee-percentage,
              annual-fee: annual-fee,
              created-at: burn-block-height,
              active: true
            }
          )
          (var-set total-properties (+ (var-get total-properties) u1))
          (ok property-id)
        )
      )
    )
  )
)

(define-public (update-fee (property-id uint) (new-fee-percentage uint) (new-annual-fee uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic property))))
        (err ERR-UNAUTHORIZED)
        (if (> new-fee-percentage u100)
          (err ERR-INVALID-PERCENTAGE)
          (begin
            (map-set fee-history
              { property-id: property-id, timestamp: burn-block-height }
              {
                old-fee-percentage: (get fee-percentage (unwrap-panic property)),
                new-fee-percentage: new-fee-percentage,
                changed-by: tx-sender
              }
            )
            (map-set properties
              { property-id: property-id }
              (merge (unwrap-panic property) {
                fee-percentage: new-fee-percentage,
                annual-fee: new-annual-fee
              })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (assign-manager (property-id uint) (manager-address principal))
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic property))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set property-managers
            { property-id: property-id }
            {
              manager-address: manager-address,
              assigned-at: burn-block-height
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-property (property-id uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic property))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set properties
            { property-id: property-id }
            (merge (unwrap-panic property) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-property-manager (property-id uint))
  (map-get? property-managers { property-id: property-id })
)

(define-read-only (get-total-properties)
  (ok (var-get total-properties))
)
