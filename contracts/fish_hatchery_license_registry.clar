;; title: fish_hatchery_license_registry
;; version: 1.0.0
;; summary: Smart contract for Fish Hatchery License Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-LICENSE (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-EXPIRED (err u410))

(define-constant LICENSE-VALIDITY-BLOCKS u52560)

(define-data-var next-license-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map licenses
  { license-id: uint }
  {
    hatchery-name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 150),
    capacity: uint,
    issued-at: uint,
    expires-at: uint,
    is-active: bool
  }
)

(define-map license-by-owner
  { owner: principal }
  { license-id: uint }
)

(define-map inspection-records
  { license-id: uint, inspection-id: uint }
  {
    inspector: principal,
    inspection-date: uint,
    status: (string-ascii 20),
    notes: (string-ascii 200)
  }
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (and (get is-active license) (<= burn-block-height (get expires-at license)))
    false
  )
)

(define-read-only (get-owner-license (owner principal))
  (map-get? license-by-owner { owner: owner })
)

(define-public (issue-license (hatchery-name (string-ascii 100)) (location (string-ascii 150)) (capacity uint))
  (let ((license-id (var-get next-license-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set licenses
          { license-id: license-id }
          {
            hatchery-name: hatchery-name,
            owner: tx-sender,
            location: location,
            capacity: capacity,
            issued-at: burn-block-height,
            expires-at: (+ burn-block-height LICENSE-VALIDITY-BLOCKS),
            is-active: true
          }
        )
        (map-set license-by-owner { owner: tx-sender } { license-id: license-id })
        (var-set next-license-id (+ license-id u1))
        (ok license-id)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (renew-license (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license
    (if (is-eq tx-sender (get owner license))
      (begin
        (map-set licenses
          { license-id: license-id }
          (merge license { expires-at: (+ burn-block-height LICENSE-VALIDITY-BLOCKS), is-active: true })
        )
        (ok license-id)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (revoke-license (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set licenses
          { license-id: license-id }
          (merge license { is-active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (record-inspection (license-id uint) (inspection-id uint) (status (string-ascii 20)) (notes (string-ascii 200)))
  (if (is-license-valid license-id)
    (begin
      (map-set inspection-records
        { license-id: license-id, inspection-id: inspection-id }
        {
          inspector: tx-sender,
          inspection-date: burn-block-height,
          status: status,
          notes: notes
        }
      )
      (ok inspection-id)
    )
    ERR-EXPIRED
  )
)

(define-public (update-capacity (license-id uint) (new-capacity uint))
  (match (map-get? licenses { license-id: license-id })
    license
    (if (is-eq tx-sender (get owner license))
      (begin
        (map-set licenses
          { license-id: license-id }
          (merge license { capacity: new-capacity })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)
