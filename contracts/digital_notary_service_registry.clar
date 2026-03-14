;; title: digital_notary_service_registry
;; version: 1.0.0
;; summary: Smart contract for Digital Notary Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var registry-owner principal tx-sender)
(define-data-var notary-counter uint u0)

(define-map notaries
  { notary-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    jurisdiction: (string-ascii 50),
    active: bool,
    registered-at: uint
  }
)

(define-map documents
  { doc-id: uint }
  {
    notary-id: uint,
    document-hash: (string-ascii 64),
    signer: principal,
    witnessed-at: uint,
    expiration: uint
  }
)

(define-map notary-by-address
  { address: principal }
  { notary-id: uint }
)

(define-public (register-notary (name (string-ascii 100)) (license (string-ascii 50)) (jurisdiction (string-ascii 50)))
  (let ((notary-id (var-get notary-counter)))
    (if (is-some (map-get? notary-by-address { address: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set notaries
          { notary-id: notary-id }
          {
            address: tx-sender,
            name: name,
            license-number: license,
            jurisdiction: jurisdiction,
            active: true,
            registered-at: burn-block-height
          }
        )
        (map-set notary-by-address
          { address: tx-sender }
          { notary-id: notary-id }
        )
        (var-set notary-counter (+ notary-id u1))
        (ok notary-id)
      )
    )
  )
)

(define-public (witness-document (doc-id uint) (document-hash (string-ascii 64)) (signer principal) (expiration-blocks uint))
  (let ((notary-lookup (map-get? notary-by-address { address: tx-sender })))
    (match notary-lookup
      notary-info
      (let ((notary-id (get notary-id notary-info)))
        (let ((notary-details (map-get? notaries { notary-id: notary-id })))
          (match notary-details
            notary
            (if (get active notary)
              (begin
                (map-set documents
                  { doc-id: doc-id }
                  {
                    notary-id: notary-id,
                    document-hash: document-hash,
                    signer: signer,
                    witnessed-at: burn-block-height,
                    expiration: (+ burn-block-height expiration-blocks)
                  }
                )
                (ok doc-id)
              )
              (err ERR-UNAUTHORIZED)
            )
            (err ERR-NOT-FOUND)
          )
        )
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (deactivate-notary (notary-id uint))
  (let ((notary-lookup (map-get? notaries { notary-id: notary-id })))
    (match notary-lookup
      notary
      (if (is-eq (get address notary) tx-sender)
        (begin
          (map-set notaries
            { notary-id: notary-id }
            (merge notary { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-document (doc-id uint))
  (let ((doc-lookup (map-get? documents { doc-id: doc-id })))
    (match doc-lookup
      doc
      (let ((notary-lookup (map-get? notaries { notary-id: (get notary-id doc) })))
        (match notary-lookup
          notary
          (if (is-eq (get address notary) tx-sender)
            (begin
              (map-delete documents { doc-id: doc-id })
              (ok true)
            )
            (err ERR-UNAUTHORIZED)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-notary (notary-id uint))
  (map-get? notaries { notary-id: notary-id })
)

(define-read-only (get-document (doc-id uint))
  (map-get? documents { doc-id: doc-id })
)

(define-read-only (get-notary-id-by-address (address principal))
  (map-get? notary-by-address { address: address })
)
