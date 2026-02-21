;; title: legal_aid_service_registry
;; version: 1.0.0
;; summary: Smart contract for Legal Aid Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map services
  { service-id: uint }
  {
    name: (string-ascii 100),
    provider: principal,
    description: (string-ascii 500),
    location: (string-ascii 100),
    contact: (string-ascii 100),
    active: bool,
    created-block: uint,
    rating: uint
  }
)

(define-map service-cases
  { case-id: uint }
  {
    service-id: uint,
    client: principal,
    status: (string-ascii 20),
    created-block: uint,
    updated-block: uint
  }
)

(define-map provider-registry
  { provider: principal }
  {
    verified: bool,
    license-id: (string-ascii 50),
    joined-block: uint,
    total-cases: uint
  }
)

(define-data-var next-service-id uint u1)
(define-data-var next-case-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-provider (license-id (string-ascii 50)))
  (let ((provider tx-sender))
    (if (is-some (map-get? provider-registry { provider: provider }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set provider-registry
          { provider: provider }
          {
            verified: false,
            license-id: license-id,
            joined-block: burn-block-height,
            total-cases: u0
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (register-service (name (string-ascii 100)) (description (string-ascii 500)) (location (string-ascii 100)) (contact (string-ascii 100)))
  (let
    (
      (provider tx-sender)
      (service-id (var-get next-service-id))
      (provider-data (map-get? provider-registry { provider: provider }))
    )
    (if (is-none provider-data)
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set services
          { service-id: service-id }
          {
            name: name,
            provider: provider,
            description: description,
            location: location,
            contact: contact,
            active: true,
            created-block: burn-block-height,
            rating: u0
          }
        )
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
      )
    )
  )
)

(define-public (create-case (service-id uint) (client principal))
  (let
    (
      (service (map-get? services { service-id: service-id }))
      (case-id (var-get next-case-id))
    )
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (begin
        (map-set service-cases
          { case-id: case-id }
          {
            service-id: service-id,
            client: client,
            status: "open",
            created-block: burn-block-height,
            updated-block: burn-block-height
          }
        )
        (var-set next-case-id (+ case-id u1))
        (ok case-id)
      )
    )
  )
)

(define-public (update-case-status (case-id uint) (new-status (string-ascii 20)))
  (let
    (
      (case-data (map-get? service-cases { case-id: case-id }))
      (service (unwrap! (map-get? services { service-id: (default-to u0 (get service-id case-data)) }) (err ERR-NOT-FOUND)))
    )
    (if (and (is-some case-data) (is-eq tx-sender (get provider service)))
      (begin
        (map-set service-cases
          { case-id: case-id }
          (merge (unwrap! case-data (err ERR-NOT-FOUND)) { status: new-status, updated-block: burn-block-height })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (rate-service (service-id uint) (rating uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (or (> rating u5) (< rating u1))
        (err ERR-INVALID-INPUT)
        (begin
          (map-set services
            { service-id: service-id }
            (merge (unwrap! service (err ERR-NOT-FOUND)) { rating: rating })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-case (case-id uint))
  (map-get? service-cases { case-id: case-id })
)

(define-read-only (get-provider (provider principal))
  (map-get? provider-registry { provider: provider })
)
