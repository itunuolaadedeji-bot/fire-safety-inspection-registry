;; title: fire_safety_inspection_registry
;; version: 1.0.0
;; summary: Smart contract for Fire Safety Inspection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-inspection-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map inspections
  { inspection-id: uint }
  { 
    property-address: (string-ascii 256),
    inspector-principal: principal,
    inspection-date: uint,
    status: (string-ascii 20),
    fire-hazards-found: uint,
    pass-fail: bool
  }
)

(define-map properties
  { property-id: (string-ascii 128) }
  {
    owner: principal,
    address: (string-ascii 256),
    last-inspection-date: uint,
    inspection-count: uint
  }
)

(define-map inspectors
  { inspector-principal: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    active: bool
  }
)

(define-public (register-inspector (name (string-ascii 100)) (license-number (string-ascii 50)))
  (let ((sender tx-sender))
    (if (is-eq sender (var-get contract-owner))
      (begin
        (map-set inspectors
          { inspector-principal: sender }
          { 
            name: name,
            license-number: license-number,
            active: true
          }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (register-property (property-id (string-ascii 128)) (address (string-ascii 256)))
  (if (is-some (map-get? properties { property-id: property-id }))
    (err ERR-ALREADY-EXISTS)
    (begin
      (map-set properties
        { property-id: property-id }
        {
          owner: tx-sender,
          address: address,
          last-inspection-date: u0,
          inspection-count: u0
        }
      )
      (ok property-id)
    )
  )
)

(define-public (submit-inspection (property-id (string-ascii 128)) (hazards-found uint) (passed bool))
  (let (
    (inspector-check (map-get? inspectors { inspector-principal: tx-sender }))
    (property-check (map-get? properties { property-id: property-id }))
    (inspection-id (var-get next-inspection-id))
  )
    (if (is-none inspector-check)
      (err ERR-UNAUTHORIZED)
      (if (is-none property-check)
        (err ERR-NOT-FOUND)
        (begin
          (map-set inspections
            { inspection-id: inspection-id }
            {
              property-address: property-id,
              inspector-principal: tx-sender,
              inspection-date: burn-block-height,
              status: (if passed "PASSED" "FAILED"),
              fire-hazards-found: hazards-found,
              pass-fail: passed
            }
          )
          (let ((current-property (unwrap! property-check (err ERR-NOT-FOUND))))
            (map-set properties
              { property-id: property-id }
              {
                owner: (get owner current-property),
                address: (get address current-property),
                last-inspection-date: burn-block-height,
                inspection-count: (+ (get inspection-count current-property) u1)
              }
            )
          )
          (var-set next-inspection-id (+ inspection-id u1))
          (ok inspection-id)
        )
      )
    )
  )
)

(define-public (deactivate-inspector (inspector-principal principal))
  (let ((sender tx-sender))
    (if (is-eq sender (var-get contract-owner))
      (let ((inspector-data (map-get? inspectors { inspector-principal: inspector-principal })))
        (if (is-some inspector-data)
          (begin
            (map-set inspectors
              { inspector-principal: inspector-principal }
              {
                name: (get name (unwrap! inspector-data (err ERR-NOT-FOUND))),
                license-number: (get license-number (unwrap! inspector-data (err ERR-NOT-FOUND))),
                active: false
              }
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-property-status (property-id (string-ascii 128)))
  (map-get? properties { property-id: property-id })
)

(define-read-only (is-inspector-active (inspector-principal principal))
  (let ((inspector-data (map-get? inspectors { inspector-principal: inspector-principal })))
    (if (is-some inspector-data)
      (ok (get active (unwrap! inspector-data (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)
