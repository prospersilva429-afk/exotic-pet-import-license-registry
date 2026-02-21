;; title: exotic_pet_import_license_registry
;; version: 1.0.0
;; summary: Smart contract for Exotic Pet Import License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-EXPIRED u410)

(define-constant LICENSE-STATUS-PENDING "pending")
(define-constant LICENSE-STATUS-APPROVED "approved")
(define-constant LICENSE-STATUS-REJECTED "rejected")
(define-constant LICENSE-STATUS-EXPIRED "expired")

(define-data-var contract-owner principal tx-sender)
(define-data-var next-license-id uint u1)

(define-map licenses
  { license-id: uint }
  {
    owner: principal,
    pet-species: (string-ascii 100),
    country-origin: (string-ascii 50),
    status: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    inspected-by: (optional principal)
  }
)

(define-map importer-licenses
  { importer: principal }
  { license-ids: (list 50 uint) }
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-importer-licenses (importer principal))
  (map-get? importer-licenses { importer: importer })
)

(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license-data
      (and
        (is-eq (get status license-data) LICENSE-STATUS-APPROVED)
        (> (get expires-at license-data) burn-block-height)
      )
    false
  )
)

(define-public (create-license (pet-species (string-ascii 100)) (country-origin (string-ascii 50)) (validity-blocks uint))
  (let
    (
      (license-id (var-get next-license-id))
      (new-expires-at (+ burn-block-height validity-blocks))
    )
    (map-set licenses
      { license-id: license-id }
      {
        owner: tx-sender,
        pet-species: pet-species,
        country-origin: country-origin,
        status: LICENSE-STATUS-PENDING,
        created-at: burn-block-height,
        expires-at: new-expires-at,
        inspected-by: none
      }
    )
    (match (map-get? importer-licenses { importer: tx-sender })
      existing-data
        (map-set importer-licenses
          { importer: tx-sender }
          { license-ids: (unwrap! (as-max-len? (append (get license-ids existing-data) license-id) u50) (err ERR-INVALID-STATUS)) }
        )
      (map-set importer-licenses
        { importer: tx-sender }
        { license-ids: (list license-id) }
      )
    )
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

(define-public (approve-license (license-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? licenses { license-id: license-id })
      license-data
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { status: LICENSE-STATUS-APPROVED, inspected-by: (some tx-sender) })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (reject-license (license-id uint) (reason (string-ascii 200)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? licenses { license-id: license-id })
      license-data
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { status: LICENSE-STATUS-REJECTED, inspected-by: (some tx-sender) })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-license (license-id uint) (additional-blocks uint))
  (match (map-get? licenses { license-id: license-id })
    license-data
      (if (not (is-eq tx-sender (get owner license-data)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { expires-at: (+ (get expires-at license-data) additional-blocks) })
          )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)
