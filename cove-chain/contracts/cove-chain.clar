;; LogiCove Chain - Carbon Footprint Tracking

;; ---- Constants -------------------------------------------------------

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED      (err u100))
(define-constant ERR-PRODUCT-NOT-FOUND   (err u101))
(define-constant ERR-EVENT-NOT-FOUND     (err u102))
(define-constant ERR-INVALID-AMOUNT      (err u103))
(define-constant ERR-ALREADY-EXISTS      (err u104))
(define-constant ERR-NOT-FOUND           (err u105))

;; ---- Data Maps & Vars ------------------------------------------------

;; Authorized Carbon Provenance Oracles
(define-map oracles principal bool)

;; Authorized supply-chain validators
(define-map validators principal bool)

;; Product registry
;; product-id => { owner, name, total-carbon-mg (milligrams CO2e), active }
(define-map products
  { product-id: uint }
  { owner:          principal,
    name:           (string-ascii 64),
    total-carbon-mg: uint,
    active:         bool })

;; Carbon events (individual carbon-generating activities)
;; event-id => details
(define-map carbon-events
  { event-id: uint }
  { product-id:   uint,
    reporter:     principal,
    stage:        (string-ascii 32),   ;; e.g. "extraction", "transport", "retail"
    carbon-mg:    uint,                ;; milligrams CO2e
    timestamp:    uint,
    verified:     bool })

;; Product lineage: ordered list of event-ids per product
;; stored as a counter + per-index map (simple linked list substitute)
(define-map product-event-count { product-id: uint } { count: uint })
(define-map product-event-index
  { product-id: uint, index: uint }
  { event-id: uint })

;; Carbon Reputation Token (CRT) balances
(define-map crt-balances principal uint)

;; Carbon offset ledger: credits available for trading (in mg CO2e)
(define-map offset-credits principal uint)

;; Monotonic counters
(define-data-var next-product-id uint u1)
(define-data-var next-event-id   uint u1)

;; ---- Private Helpers -------------------------------------------------

(define-private (is-oracle (addr principal))
  (default-to false (map-get? oracles addr)))

(define-private (is-validator (addr principal))
  (default-to false (map-get? validators addr)))

(define-private (is-owner)
  (is-eq tx-sender CONTRACT-OWNER))

;; Mint CRT tokens to an address
(define-private (mint-crt (recipient principal) (amount uint))
  (let ((current (default-to u0 (map-get? crt-balances recipient))))
    (map-set crt-balances recipient (+ current amount))))

;; ---- Admin Functions -------------------------------------------------

(define-public (add-oracle (addr principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set oracles addr true)
    (ok true)))

(define-public (remove-oracle (addr principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-delete oracles addr)
    (ok true)))

(define-public (add-validator (addr principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set validators addr true)
    ;; Validators receive an initial CRT stake reward
    (mint-crt addr u1000)
    (ok true)))

(define-public (remove-validator (addr principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-delete validators addr)
    (ok true)))

;; ---- Product Registry ------------------------------------------------

;; Register a new product; caller becomes owner
(define-public (register-product (name (string-ascii 64)))
  (let ((pid (var-get next-product-id)))
    (map-set products
      { product-id: pid }
      { owner:          tx-sender,
        name:           name,
        total-carbon-mg: u0,
        active:         true })
    (map-set product-event-count { product-id: pid } { count: u0 })
    (var-set next-product-id (+ pid u1))
    (ok pid)))

;; Deactivate a product (owner or contract owner)
(define-public (deactivate-product (product-id uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id })
                           ERR-PRODUCT-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get owner product)) (is-owner))
              ERR-NOT-AUTHORIZED)
    (map-set products { product-id: product-id }
      (merge product { active: false }))
    (ok true)))

;; ---- Carbon Event Recording ------------------------------------------

;; Record a carbon event for a product.
;; Caller must be an authorized oracle or the product owner.
(define-public (record-carbon-event
    (product-id uint)
    (stage      (string-ascii 32))
    (carbon-mg  uint))
  (let (
    (product  (unwrap! (map-get? products { product-id: product-id })
                        ERR-PRODUCT-NOT-FOUND))
    (eid      (var-get next-event-id))
    (ec       (default-to { count: u0 }
                (map-get? product-event-count { product-id: product-id })))
    (idx      (get count ec))
  )
    (asserts! (or (is-oracle tx-sender)
                  (is-eq tx-sender (get owner product)))
              ERR-NOT-AUTHORIZED)
    (asserts! (> carbon-mg u0) ERR-INVALID-AMOUNT)

    ;; Store the event
    (map-set carbon-events
      { event-id: eid }
      { product-id:  product-id,
        reporter:    tx-sender,
        stage:       stage,
        carbon-mg:   carbon-mg,
        timestamp:   block-height,
        verified:    false })

    ;; Append to product lineage
    (map-set product-event-index
      { product-id: product-id, index: idx }
      { event-id: eid })
    (map-set product-event-count
      { product-id: product-id }
      { count: (+ idx u1) })

    ;; Update product total carbon
    (map-set products { product-id: product-id }
      (merge product
        { total-carbon-mg: (+ (get total-carbon-mg product) carbon-mg) }))

    (var-set next-event-id (+ eid u1))
    (ok eid)))

;; Verify a carbon event (oracle or validator only)
(define-public (verify-carbon-event (event-id uint))
  (let ((ev (unwrap! (map-get? carbon-events { event-id: event-id })
                      ERR-EVENT-NOT-FOUND)))
    (asserts! (or (is-oracle tx-sender) (is-validator tx-sender))
              ERR-NOT-AUTHORIZED)
    (map-set carbon-events { event-id: event-id }
      (merge ev { verified: true }))
    ;; Reward verifier with CRT
    (mint-crt tx-sender u10)
    (ok true)))

;; ---- Carbon Offset Trading -------------------------------------------

;; Deposit offset credits (oracle-attested external offset certificates)
(define-public (deposit-offsets (amount-mg uint))
  (begin
    (asserts! (is-oracle tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount-mg u0) ERR-INVALID-AMOUNT)
    (let ((current (default-to u0 (map-get? offset-credits tx-sender))))
      (map-set offset-credits tx-sender (+ current amount-mg)))
    (ok true)))

;; Transfer offset credits between principals
(define-public (transfer-offsets (recipient principal) (amount-mg uint))
  (let ((sender-balance (default-to u0 (map-get? offset-credits tx-sender))))
    (asserts! (>= sender-balance amount-mg) ERR-INVALID-AMOUNT)
    (asserts! (> amount-mg u0) ERR-INVALID-AMOUNT)
    (let ((recipient-balance (default-to u0 (map-get? offset-credits recipient))))
      (map-set offset-credits tx-sender    (- sender-balance amount-mg))
      (map-set offset-credits recipient    (+ recipient-balance amount-mg))
      ;; Reward sender with CRT for trading offsets
      (mint-crt tx-sender u5)
      (ok true))))

;; ---- CRT Token Transfers ---------------------------------------------

(define-public (transfer-crt (recipient principal) (amount uint))
  (let ((sender-balance (default-to u0 (map-get? crt-balances tx-sender))))
    (asserts! (>= sender-balance amount) ERR-INVALID-AMOUNT)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (let ((recipient-balance (default-to u0 (map-get? crt-balances recipient))))
      (map-set crt-balances tx-sender    (- sender-balance amount))
      (map-set crt-balances recipient    (+ recipient-balance amount))
      (ok true))))

;; ---- Read-Only Views -------------------------------------------------

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id }))

(define-read-only (get-carbon-event (event-id uint))
  (map-get? carbon-events { event-id: event-id }))

;; Get event-id at a specific position in a product's lineage
(define-read-only (get-product-event-at (product-id uint) (index uint))
  (map-get? product-event-index { product-id: product-id, index: index }))

(define-read-only (get-product-event-count (product-id uint))
  (default-to { count: u0 }
    (map-get? product-event-count { product-id: product-id })))

(define-read-only (get-crt-balance (addr principal))
  (default-to u0 (map-get? crt-balances addr)))

(define-read-only (get-offset-balance (addr principal))
  (default-to u0 (map-get? offset-credits addr)))

(define-read-only (is-authorized-oracle (addr principal))
  (is-oracle addr))

(define-read-only (is-authorized-validator (addr principal))
  (is-validator addr))

(define-read-only (get-next-product-id)
  (var-get next-product-id))

(define-read-only (get-next-event-id)
  (var-get next-event-id))
