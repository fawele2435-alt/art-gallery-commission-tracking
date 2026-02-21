;; title: art_gallery_commission_tracking
;; version: 1.0.0
;; summary: Smart contract for Art Gallery Commission Tracking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-commissions uint u0)

(define-map artworks
  { artwork-id: uint }
  {
    title: (string-ascii 100),
    artist: principal,
    sale-price: uint,
    commission-rate: uint,
    created-at: uint
  }
)

(define-map commission-records
  { commission-id: uint }
  {
    artwork-id: uint,
    gallery-owner: principal,
    commission-amount: uint,
    status: (string-ascii 20),
    paid-at: (optional uint)
  }
)

(define-map artist-commissions
  { artist: principal }
  { total-earned: uint, commission-count: uint }
)

(define-data-var next-artwork-id uint u1)
(define-data-var next-commission-id uint u1)

(define-public (register-artwork (title (string-ascii 100)) (sale-price uint) (commission-rate uint))
  (let ((artwork-id (var-get next-artwork-id)))
    (if (> commission-rate u100)
      (err ERR-INVALID-AMOUNT)
      (begin
        (map-set artworks
          { artwork-id: artwork-id }
          {
            title: title,
            artist: tx-sender,
            sale-price: sale-price,
            commission-rate: commission-rate,
            created-at: burn-block-height
          }
        )
        (var-set next-artwork-id (+ artwork-id u1))
        (ok artwork-id)
      )
    )
  )
)

(define-public (record-commission (artwork-id uint) (gallery-owner principal))
  (let (
    (artwork (map-get? artworks { artwork-id: artwork-id }))
    (commission-id (var-get next-commission-id))
  )
    (match artwork
      art-data
      (let ((commission-amount (/ (* (get sale-price art-data) (get commission-rate art-data)) u100)))
        (map-set commission-records
          { commission-id: commission-id }
          {
            artwork-id: artwork-id,
            gallery-owner: gallery-owner,
            commission-amount: commission-amount,
            status: "pending",
            paid-at: none
          }
        )
        (var-set next-commission-id (+ commission-id u1))
        (var-set total-commissions (+ (var-get total-commissions) commission-amount))
        (ok commission-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-commission-paid (commission-id uint))
  (let ((commission (map-get? commission-records { commission-id: commission-id })))
    (if (is-eq tx-sender (var-get contract-owner))
      (match commission
        comm-data
        (begin
          (map-set commission-records
            { commission-id: commission-id }
            (merge comm-data { status: "paid", paid-at: (some burn-block-height) })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (update-artist-earnings (artist principal) (commission-amount uint))
  (let ((artist-data (map-get? artist-commissions { artist: artist })))
    (match artist-data
      data
      (begin
        (map-set artist-commissions
          { artist: artist }
          {
            total-earned: (+ (get total-earned data) commission-amount),
            commission-count: (+ (get commission-count data) u1)
          }
        )
        (ok true)
      )
      (begin
        (map-set artist-commissions
          { artist: artist }
          { total-earned: commission-amount, commission-count: u1 }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-commission (commission-id uint))
  (map-get? commission-records { commission-id: commission-id })
)

(define-read-only (get-artist-earnings (artist principal))
  (map-get? artist-commissions { artist: artist })
)

(define-read-only (get-total-commissions)
  (var-get total-commissions)
)
