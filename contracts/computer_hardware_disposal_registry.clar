;; title: computer_hardware_disposal_registry
;; version: 1.0.0
;; summary: Smart contract for Computer Hardware Disposal Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-device-id uint u0)
(define-data-var total-disposed uint u0)

(define-map devices
  { device-id: uint }
  {
    serial-number: (string-ascii 50),
    device-type: (string-ascii 30),
    owner: principal,
    status: (string-ascii 20),
    registered-at: uint,
    disposed-at: (optional uint),
    disposal-method: (optional (string-ascii 40))
  }
)

(define-map device-by-serial
  { serial: (string-ascii 50) }
  { device-id: uint }
)

(define-map disposal-certificates
  { device-id: uint }
  {
    certificate-id: (string-ascii 60),
    issued-at: uint,
    recycler: principal,
    environmental-impact: (string-ascii 100)
  }
)

(define-read-only (get-device (device-id uint))
  (map-get? devices { device-id: device-id })
)

(define-read-only (get-total-disposed)
  (ok (var-get total-disposed))
)

(define-read-only (device-exists (serial (string-ascii 50)))
  (is-some (map-get? device-by-serial { serial: serial }))
)

(define-public (register-device (serial (string-ascii 50)) (device-type (string-ascii 30)))
  (let ((device-id (var-get next-device-id)))
    (if (device-exists serial)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set devices
          { device-id: device-id }
          {
            serial-number: serial,
            device-type: device-type,
            owner: tx-sender,
            status: "registered",
            registered-at: burn-block-height,
            disposed-at: none,
            disposal-method: none
          }
        )
        (map-set device-by-serial
          { serial: serial }
          { device-id: device-id }
        )
        (var-set next-device-id (+ device-id u1))
        (ok device-id)
      )
    )
  )
)

(define-public (mark-for-disposal (device-id uint) (method (string-ascii 40)))
  (let ((device (map-get? devices { device-id: device-id })))
    (match device
      device-data
      (if (is-eq (get owner device-data) tx-sender)
        (begin
          (map-set devices
            { device-id: device-id }
            (merge device-data {
              status: "pending-disposal",
              disposal-method: (some method)
            })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-disposal (device-id uint) (cert-id (string-ascii 60)) (impact (string-ascii 100)))
  (let ((device (map-get? devices { device-id: device-id })))
    (if (is-eq tx-sender CONTRACT-OWNER)
      (match device
        device-data
        (begin
          (map-set devices
            { device-id: device-id }
            (merge device-data {
              status: "disposed",
              disposed-at: (some burn-block-height)
            })
          )
          (map-set disposal-certificates
            { device-id: device-id }
            {
              certificate-id: cert-id,
              issued-at: burn-block-height,
              recycler: tx-sender,
              environmental-impact: impact
            }
          )
          (var-set total-disposed (+ (var-get total-disposed) u1))
          (ok cert-id)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (get-disposal-certificate (device-id uint))
  (match (map-get? disposal-certificates { device-id: device-id })
    cert
    (ok cert)
    (err ERR-NOT-FOUND)
  )
)
