;; ========================
;; CONSTANTS
;; ========================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED   (err u100))
(define-constant ERR-LISTING-EXISTS   (err u101))
(define-constant ERR-NOT-FOUND        (err u102))
(define-constant ERR-ALREADY-RENTED   (err u103))
(define-constant ERR-LEASE-ACTIVE     (err u104))
(define-constant ERR-LEASE-EXPIRED    (err u105))
(define-constant ERR-INVALID-INPUT    (err u106))
(define-constant ERR-TRANSFER-FAILED  (err u107))
(define-constant ERR-NOT-RENTED       (err u108))

(define-constant MIN-DURATION u144)   ;; ~1 day in blocks
(define-constant MAX-DURATION u52560) ;; ~1 year in blocks

;; ========================
;; NFT DEFINITION
;; ========================

(define-non-fungible-token canvas-asset uint)

;; ========================
;; DATA MAPS & VARS
;; ========================

(define-data-var asset-count uint u0)

;; Rental listings created by owners
(define-map listings
  { asset-id: uint }
  {
    owner:        principal,
    price-per-lease: uint,
    duration:     uint,
    listed-at:    uint,
    is-active:    bool
  }
)

;; Active lease records
(define-map leases
  { asset-id: uint }
  {
    borrower:   principal,
    start-block: uint,
    end-block:  uint,
    paid:       uint
  }
)

;; Track original owner for reclamation after lease
(define-map asset-owners
  { asset-id: uint }
  { owner: principal }
)

;; ========================
;; PRIVATE HELPERS
;; ========================

(define-private (is-listing-active (asset-id uint))
  (match (map-get? listings { asset-id: asset-id })
    listing (get is-active listing)
    false
  )
)

(define-private (is-lease-active (asset-id uint))
  (match (map-get? leases { asset-id: asset-id })
    lease (<= stacks-block-height (get end-block lease))
    false
  )
)

(define-private (is-lease-expired (asset-id uint))
  (match (map-get? leases { asset-id: asset-id })
    lease (> stacks-block-height (get end-block lease))
    false
  )
)

(define-private (get-owner (asset-id uint))
  (get owner (unwrap-panic (map-get? asset-owners { asset-id: asset-id })))
)

;; ========================
;; MINT (for testing/demo)
;; ========================

(define-public (mint-asset)
  (let ((id (+ (var-get asset-count) u1)))
    (try! (nft-mint? canvas-asset id tx-sender))
    (map-set asset-owners { asset-id: id } { owner: tx-sender })
    (var-set asset-count id)
    (ok id)
  )
)

;; ========================
;; LISTING FUNCTIONS
;; ========================

(define-public (list-for-rent
    (asset-id uint)
    (price    uint)
    (duration uint)
  )
  (begin
    (asserts! (is-eq (some tx-sender) (nft-get-owner? canvas-asset asset-id)) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-listing-active asset-id))                               ERR-LISTING-EXISTS)
    (asserts! (not (is-lease-active asset-id))                                 ERR-ALREADY-RENTED)
    (asserts! (> price u0)                                                     ERR-INVALID-INPUT)
    (asserts! (and (>= duration MIN-DURATION) (<= duration MAX-DURATION))      ERR-INVALID-INPUT)

    ;; Transfer NFT into contract escrow
    (unwrap! (nft-transfer? canvas-asset asset-id tx-sender (as-contract tx-sender)) ERR-TRANSFER-FAILED)

    (map-set listings { asset-id: asset-id }
      {
        owner:           tx-sender,
        price-per-lease: price,
        duration:        duration,
        listed-at:       stacks-block-height,
        is-active:       true
      }
    )
    (ok true)
  )
)

(define-public (cancel-listing (asset-id uint))
  (let (
    (listing (unwrap! (map-get? listings { asset-id: asset-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner listing)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active listing)               ERR-NOT-FOUND)
    (asserts! (not (is-lease-active asset-id))      ERR-LEASE-ACTIVE)

    ;; Return NFT to owner
    (unwrap! (as-contract (nft-transfer? canvas-asset asset-id tx-sender (get owner listing))) ERR-TRANSFER-FAILED)

    (map-set listings { asset-id: asset-id }
      (merge listing { is-active: false })
    )
    (ok true)
  )
)

;; ========================
;; LEASE FUNCTIONS
;; ========================

(define-public (rent-asset (asset-id uint))
  (let (
    (listing (unwrap! (map-get? listings { asset-id: asset-id }) ERR-NOT-FOUND))
    (price   (get price-per-lease listing))
    (dur     (get duration listing))
  )
    (asserts! (get is-active listing)          ERR-NOT-FOUND)
    (asserts! (not (is-lease-active asset-id)) ERR-ALREADY-RENTED)
    (asserts! (not (is-eq tx-sender (get owner listing))) ERR-NOT-AUTHORIZED)

    ;; Collect payment from borrower
    (unwrap! (stx-transfer? price tx-sender (get owner listing)) ERR-TRANSFER-FAILED)

    (map-set leases { asset-id: asset-id }
      {
        borrower:    tx-sender,
        start-block: stacks-block-height,
        end-block:   (+ stacks-block-height dur),
        paid:        price
      }
    )

    ;; Mark listing as no longer available
    (map-set listings { asset-id: asset-id }
      (merge listing { is-active: false })
    )
    (ok true)
  )
)

(define-public (reclaim-asset (asset-id uint))
  (let (
    (listing (unwrap! (map-get? listings { asset-id: asset-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner listing)) ERR-NOT-AUTHORIZED)
    (asserts! (is-lease-expired asset-id)           ERR-LEASE-ACTIVE)

    ;; Return NFT to original owner
    (unwrap! (as-contract (nft-transfer? canvas-asset asset-id tx-sender (get owner listing))) ERR-TRANSFER-FAILED)

    ;; Clean up lease record
    (map-delete leases { asset-id: asset-id })
    (ok true)
  )
)

;; ========================
;; READ-ONLY FUNCTIONS
;; ========================

(define-read-only (get-listing (asset-id uint))
  (map-get? listings { asset-id: asset-id })
)

(define-read-only (get-lease (asset-id uint))
  (map-get? leases { asset-id: asset-id })
)

(define-read-only (get-asset-count)
  (var-get asset-count)
)

(define-read-only (get-nft-owner (asset-id uint))
  (nft-get-owner? canvas-asset asset-id)
)

(define-read-only (check-lease-status (asset-id uint))
  (if (is-lease-active asset-id)
    (ok "active")
    (if (is-lease-expired asset-id)
      (ok "expired")
      (ok "not-rented")
    )
  )
)