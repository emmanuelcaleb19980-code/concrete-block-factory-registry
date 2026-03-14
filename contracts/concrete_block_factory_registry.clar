;; title: concrete_block_factory_registry
;; version: 1.0.0
;; summary: Smart contract for Concrete Block Factory Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INACTIVE u503)

(define-data-var factory-counter uint u0)

(define-map factories
  { factory-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    capacity-blocks-per-day: uint,
    is-active: bool,
    registration-date: uint,
    last-updated: uint
  }
)

(define-map factory-production
  { factory-id: uint }
  {
    blocks-produced: uint,
    blocks-certified: uint,
    last-production-date: uint
  }
)

(define-map owner-factories
  { owner: principal }
  { factory-ids: (list 50 uint) }
)

(define-private (is-owner (factory-id uint) (caller principal))
  (match (map-get? factories { factory-id: factory-id })
    factory-data (is-eq (get owner factory-data) caller)
    false
  )
)

(define-public (register-factory (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint))
  (let
    (
      (factory-id (+ (var-get factory-counter) u1))
      (caller tx-sender)
    )
    (if (or (is-eq capacity u0) (is-eq (len name) u0))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set factories
          { factory-id: factory-id }
          {
            owner: caller,
            name: name,
            location: location,
            capacity-blocks-per-day: capacity,
            is-active: true,
            registration-date: burn-block-height,
            last-updated: burn-block-height
          }
        )
        (map-set factory-production
          { factory-id: factory-id }
          {
            blocks-produced: u0,
            blocks-certified: u0,
            last-production-date: u0
          }
        )
        (var-set factory-counter factory-id)
        (ok factory-id)
      )
    )
  )
)

(define-public (report-production (factory-id uint) (blocks-produced uint) (blocks-certified uint))
  (if (not (is-owner factory-id tx-sender))
    (err ERR-UNAUTHORIZED)
    (match (map-get? factories { factory-id: factory-id })
      factory-data
      (if (not (get is-active factory-data))
        (err ERR-INACTIVE)
        (begin
          (map-set factory-production
            { factory-id: factory-id }
            {
              blocks-produced: blocks-produced,
              blocks-certified: blocks-certified,
              last-production-date: burn-block-height
            }
          )
          (map-set factories
            { factory-id: factory-id }
            (merge factory-data { last-updated: burn-block-height })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-capacity (factory-id uint) (new-capacity uint))
  (if (not (is-owner factory-id tx-sender))
    (err ERR-UNAUTHORIZED)
    (match (map-get? factories { factory-id: factory-id })
      factory-data
      (if (is-eq new-capacity u0)
        (err ERR-INVALID-INPUT)
        (begin
          (map-set factories
            { factory-id: factory-id }
            (merge factory-data { capacity-blocks-per-day: new-capacity, last-updated: burn-block-height })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-factory (factory-id uint))
  (if (not (is-owner factory-id tx-sender))
    (err ERR-UNAUTHORIZED)
    (match (map-get? factories { factory-id: factory-id })
      factory-data
      (begin
        (map-set factories
          { factory-id: factory-id }
          (merge factory-data { is-active: false, last-updated: burn-block-height })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-factory (factory-id uint))
  (map-get? factories { factory-id: factory-id })
)

(define-read-only (get-production-stats (factory-id uint))
  (map-get? factory-production { factory-id: factory-id })
)

(define-read-only (get-total-factories)
  (var-get factory-counter)
)
