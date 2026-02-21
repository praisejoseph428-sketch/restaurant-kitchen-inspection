;; title: restaurant_kitchen_inspection
;; version: 1.0.0
;; summary: Smart contract for Restaurant Kitchen Inspection

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-SCORE u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-inspection-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map restaurants { id: uint } {
  name: (string-ascii 100),
  address: (string-ascii 150),
  owner: principal,
  created-at: uint
})

(define-map inspections { id: uint } {
  restaurant-id: uint,
  inspector: principal,
  score: uint,
  violations: uint,
  status: (string-ascii 20),
  notes: (string-ascii 500),
  inspection-date: uint
})

(define-map inspector-registry { address: principal } {
  name: (string-ascii 50),
  certified: bool,
  certified-at: uint
})

(define-public (register-restaurant (name (string-ascii 100)) (address (string-ascii 150)))
  (let ((rest-id (var-get next-inspection-id)))
    (if (is-none (map-get? restaurants { id: rest-id }))
      (begin
        (map-set restaurants { id: rest-id } {
          name: name,
          address: address,
          owner: tx-sender,
          created-at: burn-block-height
        })
        (var-set next-inspection-id (+ rest-id u1))
        (ok rest-id)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (certify-inspector (inspector principal) (name (string-ascii 50)))
  (if (is-eq tx-sender (var-get contract-owner))
    (begin
      (map-set inspector-registry { address: inspector } {
        name: name,
        certified: true,
        certified-at: burn-block-height
      })
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (submit-inspection (restaurant-id uint) (score uint) (violations uint) (notes (string-ascii 500)))
  (let ((inspector-check (map-get? inspector-registry { address: tx-sender })))
    (if (and (is-some inspector-check) (<= score u100) (> score u0))
      (let ((insp-id (var-get next-inspection-id)))
        (map-set inspections { id: insp-id } {
          restaurant-id: restaurant-id,
          inspector: tx-sender,
          score: score,
          violations: violations,
          status: (if (>= score u80) "pass" "fail"),
          notes: notes,
          inspection-date: burn-block-height
        })
        (var-set next-inspection-id (+ insp-id u1))
        (ok insp-id)
      )
      (if (is-none inspector-check) (err ERR-UNAUTHORIZED) (err ERR-INVALID-SCORE))
    )
  )
)

(define-public (appeal-inspection (inspection-id uint) (reason (string-ascii 300)))
  (let ((insp (map-get? inspections { id: inspection-id })))
    (if (is-some insp)
      (let ((insp-data (unwrap-panic insp)))
        (if (is-eq (get restaurant-id insp-data) inspection-id)
          (ok true)
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-restaurant (id uint))
  (map-get? restaurants { id: id })
)

(define-read-only (get-inspection (id uint))
  (map-get? inspections { id: id })
)

(define-read-only (get-inspector-status (inspector principal))
  (map-get? inspector-registry { address: inspector })
)
