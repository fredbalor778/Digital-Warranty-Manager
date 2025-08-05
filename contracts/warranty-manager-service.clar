;; Digital Warranty Manager
;; A comprehensive warranty tracking system for products with expiration dates and claim processing

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_WARRANTY_NOT_FOUND (err u101))
(define-constant ERR_WARRANTY_EXPIRED (err u102))
(define-constant ERR_WARRANTY_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_DURATION (err u104))
(define-constant ERR_CLAIM_NOT_FOUND (err u105))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u106))
(define-constant ERR_INVALID_STATUS (err u107))
(define-constant ERR_CANNOT_TRANSFER_TO_SELF (err u108))
(define-constant ERR_INVALID_PRODUCT_ID (err u109))

;; Data Variables
(define-data-var next-warranty-id uint u1)
(define-data-var next-claim-id uint u1)

;; Warranty status constants
(define-constant WARRANTY_ACTIVE u1)
(define-constant WARRANTY_EXPIRED u2)
(define-constant WARRANTY_VOIDED u3)

;; Claim status constants
(define-constant CLAIM_PENDING u1)
(define-constant CLAIM_APPROVED u2)
(define-constant CLAIM_REJECTED u3)
(define-constant CLAIM_COMPLETED u4)

;; Data Maps
(define-map warranties
  uint
  {
    product-id: (string-ascii 50),
    owner: principal,
    manufacturer: principal,
    purchase-date: uint,
    warranty-duration: uint, ;; in blocks
    expiration-block: uint,
    status: uint,
    product-model: (string-ascii 100),
    serial-number: (string-ascii 50),
    purchase-price: uint,
    transferable: bool
  }
)

(define-map warranty-claims
  uint
  {
    warranty-id: uint,
    claimant: principal,
    claim-type: (string-ascii 50), ;; "repair", "replacement", "refund"
    description: (string-ascii 500),
    claim-date: uint,
    status: uint,
    resolution: (optional (string-ascii 500)),
    processed-by: (optional principal),
    processing-date: (optional uint)
  }
)

(define-map product-warranties
  (string-ascii 50)
  uint
)

(define-map user-warranties
  principal
  (list 100 uint)
)

(define-map manufacturer-warranties
  principal
  (list 1000 uint)
)

;; Repair tracking
(define-map warranty-repairs
  uint
  {
    warranty-id: uint,
    repair-date: uint,
    repair-type: (string-ascii 100),
    repair-cost: uint,
    repair-description: (string-ascii 500),
    repaired-by: principal,
    parts-replaced: (optional (string-ascii 300))
  }
)

(define-data-var next-repair-id uint u1)

;; Read-only functions
(define-read-only (get-warranty (warranty-id uint))
  (map-get? warranties warranty-id)
)

(define-read-only (get-warranty-claim (claim-id uint))
  (map-get? warranty-claims claim-id)
)

(define-read-only (get-warranty-by-product (product-id (string-ascii 50)))
  (match (map-get? product-warranties product-id)
    warranty-id (get-warranty warranty-id)
    none
  )
)

(define-read-only (get-user-warranties (user principal))
  (default-to (list) (map-get? user-warranties user))
)

(define-read-only (get-manufacturer-warranties (manufacturer principal))
  (default-to (list) (map-get? manufacturer-warranties manufacturer))
)

(define-read-only (is-warranty-active (warranty-id uint))
  (match (get-warranty warranty-id)
    warranty (and
               (is-eq (get status warranty) WARRANTY_ACTIVE)
               (> (get expiration-block warranty) stacks-block-height))
    false
  )
)

(define-read-only (get-warranty-repair (repair-id uint))
  (map-get? warranty-repairs repair-id)
)

(define-read-only (get-contract-info)
  {
    total-warranties: (- (var-get next-warranty-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    total-repairs: (- (var-get next-repair-id) u1),
    contract-owner: CONTRACT_OWNER
  }
)

;; Private functions
(define-private (add-warranty-to-user (user principal) (warranty-id uint))
  (let ((current-warranties (get-user-warranties user)))
    (map-set user-warranties user (unwrap-panic (as-max-len? (append current-warranties warranty-id) u100)))
  )
)

(define-private (add-warranty-to-manufacturer (manufacturer principal) (warranty-id uint))
  (let ((current-warranties (get-manufacturer-warranties manufacturer)))
    (map-set manufacturer-warranties manufacturer (unwrap-panic (as-max-len? (append current-warranties warranty-id) u1000)))
  )
)

;; Public functions

;; Register a new warranty
(define-public (register-warranty
  (product-id (string-ascii 50))
  (owner principal)
  (warranty-duration uint)
  (product-model (string-ascii 100))
  (serial-number (string-ascii 50))
  (purchase-price uint)
  (transferable bool))

  (let ((warranty-id (var-get next-warranty-id))
        (current-block stacks-block-height)
        (expiration-block (+ current-block warranty-duration)))

    ;; Validate inputs
    (asserts! (> (len product-id) u0) ERR_INVALID_PRODUCT_ID)
    (asserts! (> warranty-duration u0) ERR_INVALID_DURATION)
    (asserts! (is-none (map-get? product-warranties product-id)) ERR_WARRANTY_ALREADY_EXISTS)

    ;; Create warranty record
    (map-set warranties warranty-id {
      product-id: product-id,
      owner: owner,
      manufacturer: tx-sender,
      purchase-date: current-block,
      warranty-duration: warranty-duration,
      expiration-block: expiration-block,
      status: WARRANTY_ACTIVE,
      product-model: product-model,
      serial-number: serial-number,
      purchase-price: purchase-price,
      transferable: transferable
    })

    ;; Update mappings
    (map-set product-warranties product-id warranty-id)
    (add-warranty-to-user owner warranty-id)
    (add-warranty-to-manufacturer tx-sender warranty-id)

    ;; Increment warranty counter
    (var-set next-warranty-id (+ warranty-id u1))

    (ok warranty-id)
  )
)

;; Transfer warranty ownership
(define-public (transfer-warranty (warranty-id uint) (new-owner principal))
  (match (get-warranty warranty-id)
    warranty
    (begin
      ;; Validate transfer conditions
      (asserts! (is-eq tx-sender (get owner warranty)) ERR_UNAUTHORIZED)
      (asserts! (not (is-eq tx-sender new-owner)) ERR_CANNOT_TRANSFER_TO_SELF)
      (asserts! (get transferable warranty) ERR_UNAUTHORIZED)
      (asserts! (is-warranty-active warranty-id) ERR_WARRANTY_EXPIRED)

      ;; Update warranty ownership
      (map-set warranties warranty-id (merge warranty { owner: new-owner }))

      ;; Update user mappings
      (add-warranty-to-user new-owner warranty-id)

      (ok true)
    )
    ERR_WARRANTY_NOT_FOUND
  )
)

;; File a warranty claim
(define-public (file-claim
  (warranty-id uint)
  (claim-type (string-ascii 50))
  (description (string-ascii 500)))

  (let ((claim-id (var-get next-claim-id)))
    (match (get-warranty warranty-id)
      warranty
      (begin
        ;; Validate claim conditions
        (asserts! (is-eq tx-sender (get owner warranty)) ERR_UNAUTHORIZED)
        (asserts! (is-warranty-active warranty-id) ERR_WARRANTY_EXPIRED)
        (asserts! (> (len claim-type) u0) ERR_INVALID_STATUS)
        (asserts! (> (len description) u0) ERR_INVALID_STATUS)

        ;; Create claim record
        (map-set warranty-claims claim-id {
          warranty-id: warranty-id,
          claimant: tx-sender,
          claim-type: claim-type,
          description: description,
          claim-date: stacks-block-height,
          status: CLAIM_PENDING,
          resolution: none,
          processed-by: none,
          processing-date: none
        })

        ;; Increment claim counter
        (var-set next-claim-id (+ claim-id u1))

        (ok claim-id)
      )
      ERR_WARRANTY_NOT_FOUND
    )
  )
)

;; Process a warranty claim (manufacturer only)
(define-public (process-claim
  (claim-id uint)
  (new-status uint)
  (resolution (string-ascii 500)))

  (match (get-warranty-claim claim-id)
    claim
    (match (get-warranty (get warranty-id claim))
      warranty
      (begin
        ;; Validate processing conditions
        (asserts! (is-eq tx-sender (get manufacturer warranty)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status claim) CLAIM_PENDING) ERR_CLAIM_ALREADY_PROCESSED)
        (asserts! (or (is-eq new-status CLAIM_APPROVED)
                     (is-eq new-status CLAIM_REJECTED)
                     (is-eq new-status CLAIM_COMPLETED)) ERR_INVALID_STATUS)

        ;; Update claim status
        (map-set warranty-claims claim-id (merge claim {
          status: new-status,
          resolution: (some resolution),
          processed-by: (some tx-sender),
          processing-date: (some stacks-block-height)
        }))

        (ok true)
      )
      ERR_WARRANTY_NOT_FOUND
    )
    ERR_CLAIM_NOT_FOUND
  )
)

;; Record a repair
(define-public (record-repair
  (warranty-id uint)
  (repair-type (string-ascii 100))
  (repair-cost uint)
  (repair-description (string-ascii 500))
  (parts-replaced (optional (string-ascii 300))))

  (let ((repair-id (var-get next-repair-id)))
    (match (get-warranty warranty-id)
      warranty
      (begin
        ;; Validate repair conditions
        (asserts! (is-eq tx-sender (get manufacturer warranty)) ERR_UNAUTHORIZED)
        (asserts! (> (len repair-type) u0) ERR_INVALID_STATUS)
        (asserts! (> (len repair-description) u0) ERR_INVALID_STATUS)

        ;; Create repair record
        (map-set warranty-repairs repair-id {
          warranty-id: warranty-id,
          repair-date: stacks-block-height,
          repair-type: repair-type,
          repair-cost: repair-cost,
          repair-description: repair-description,
          repaired-by: tx-sender,
          parts-replaced: parts-replaced
        })

        ;; Increment repair counter
        (var-set next-repair-id (+ repair-id u1))

        (ok repair-id)
      )
      ERR_WARRANTY_NOT_FOUND
    )
  )
)

;; Void a warranty (manufacturer only)
(define-public (void-warranty (warranty-id uint) (reason (string-ascii 200)))
  (match (get-warranty warranty-id)
    warranty
    (begin
      ;; Validate void conditions
      (asserts! (is-eq tx-sender (get manufacturer warranty)) ERR_UNAUTHORIZED)
      (asserts! (not (is-eq (get status warranty) WARRANTY_VOIDED)) ERR_INVALID_STATUS)
      (asserts! (> (len reason) u0) ERR_INVALID_STATUS)

      ;; Update warranty status
      (map-set warranties warranty-id (merge warranty { status: WARRANTY_VOIDED }))

      (ok true)
    )
    ERR_WARRANTY_NOT_FOUND
  )
)

;; Emergency functions (contract owner only)
(define-public (emergency-pause-warranty (warranty-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (get-warranty warranty-id)
      warranty
      (begin
        (map-set warranties warranty-id (merge warranty { status: WARRANTY_VOIDED }))
        (ok true)
      )
      ERR_WARRANTY_NOT_FOUND
    )
  )
)
