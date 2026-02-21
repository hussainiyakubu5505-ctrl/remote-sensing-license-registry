;; title: remote_sensing_license_registry
;; version: 1.0.0
;; summary: Smart contract for Remote Sensing License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-INVALID-SATELLITE u400)

(define-constant LICENSE-DURATION u52560)
(define-constant MAX-SATELLITES u100)

(define-data-var license-counter uint u0)
(define-data-var admin principal tx-sender)

(define-map licenses
  { license-id: uint }
  {
    licensee: principal,
    satellite-id: (string-ascii 20),
    region: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 10)
  }
)

(define-map satellite-registry
  { satellite-id: (string-ascii 20) }
  {
    operator: principal,
    resolution-meters: uint,
    active: bool,
    registered-at: uint
  }
)

(define-map licensee-count
  { licensee: principal }
  { count: uint }
)

(define-read-only (is-admin (caller principal))
  (is-eq caller (var-get admin))
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-satellite (satellite-id (string-ascii 20)))
  (map-get? satellite-registry { satellite-id: satellite-id })
)

(define-read-only (is-license-active (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (and
      (is-eq (get status license) "active")
      (< burn-block-height (get expires-at license))
    )
    false
  )
)

(define-public (register-satellite
  (satellite-id (string-ascii 20))
  (resolution-meters uint)
)
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? satellite-registry { satellite-id: satellite-id })) (err ERR-ALREADY-EXISTS))
    (map-set satellite-registry
      { satellite-id: satellite-id }
      {
        operator: tx-sender,
        resolution-meters: resolution-meters,
        active: true,
        registered-at: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (issue-license
  (licensee principal)
  (satellite-id (string-ascii 20))
  (region (string-ascii 50))
)
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (is-some (map-get? satellite-registry { satellite-id: satellite-id })) (err ERR-INVALID-SATELLITE))
    (let (
      (new-id (+ (var-get license-counter) u1))
      (current-count (match (map-get? licensee-count { licensee: licensee }) count count { count: u0 }))
    )
      (asserts! (< (get count current-count) MAX-SATELLITES) (err u429))
      (var-set license-counter new-id)
      (map-set licenses
        { license-id: new-id }
        {
          licensee: licensee,
          satellite-id: satellite-id,
          region: region,
          issued-at: burn-block-height,
          expires-at: (+ burn-block-height LICENSE-DURATION),
          status: "active"
        }
      )
      (map-set licensee-count
        { licensee: licensee }
        { count: (+ (get count current-count) u1) }
      )
      (ok new-id)
    )
  )
)

(define-public (revoke-license (license-id uint))
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (match (map-get? licenses { license-id: license-id })
      license (begin
        (map-set licenses
          { license-id: license-id }
          (merge license { status: "revoked" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-license (license-id uint))
  (begin
    (match (map-get? licenses { license-id: license-id })
      license (begin
        (asserts! (is-eq (get licensee license) tx-sender) (err ERR-UNAUTHORIZED))
        (asserts! (is-eq (get status license) "active") (err u412))
        (map-set licenses
          { license-id: license-id }
          (merge license { expires-at: (+ burn-block-height LICENSE-DURATION) })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-satellite (satellite-id (string-ascii 20)))
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (match (map-get? satellite-registry { satellite-id: satellite-id })
      sat (begin
        (map-set satellite-registry
          { satellite-id: satellite-id }
          (merge sat { active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
