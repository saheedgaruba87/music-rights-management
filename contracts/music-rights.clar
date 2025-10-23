;; music-rights
;; Records music ownership, tracks usage across platforms, and automatically distributes royalties

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-split (err u103))
(define-constant err-already-distributed (err u104))

;; Data Variables
(define-data-var song-nonce uint u0)
(define-data-var usage-nonce uint u0)
(define-data-var total-royalties uint u0)

;; Data Maps
(define-map songs
  uint
  {
    title: (string-ascii 100),
    creators: (list 10 { holder: principal, split: uint }),
    registered-at: uint,
    total-earned: uint
  }
)

(define-map song-usage
  uint
  {
    song-id: uint,
    platform: (string-ascii 50),
    play-count: uint,
    revenue: uint,
    period: uint,
    distributed: bool
  }
)

(define-map creator-earnings
  { song-id: uint, creator: principal }
  uint
)

;; Public Functions

(define-public (register-song
  (title (string-ascii 100))
  (creators (list 10 { holder: principal, split: uint }))
)
  (let
    (
      (song-id (var-get song-nonce))
      (total-split (fold + (map get-split creators) u0))
    )
    (asserts! (is-eq total-split u100) err-invalid-split)
    
    (map-set songs song-id {
      title: title,
      creators: creators,
      registered-at: block-height,
      total-earned: u0
    })
    
    (var-set song-nonce (+ song-id u1))
    (ok song-id)
  )
)

(define-public (record-usage
  (song-id uint)
  (platform (string-ascii 50))
  (play-count uint)
  (revenue uint)
  (period uint)
)
  (let
    ((usage-id (var-get usage-nonce)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? songs song-id)) err-not-found)
    
    (map-set song-usage usage-id {
      song-id: song-id,
      platform: platform,
      play-count: play-count,
      revenue: revenue,
      period: period,
      distributed: false
    })
    
    (var-set usage-nonce (+ usage-id u1))
    (ok usage-id)
  )
)

(define-public (distribute-royalties (usage-id uint))
  (let
    (
      (usage (unwrap! (map-get? song-usage usage-id) err-not-found))
      (song (unwrap! (map-get? songs (get song-id usage)) err-not-found))
    )
    (asserts! (not (get distributed usage)) err-already-distributed)
    
    ;; Distribute to all creators
    (unwrap-panic (distribute-to-creators (get creators song) (get song-id usage) (get revenue usage)))
    
    ;; Update usage as distributed
    (map-set song-usage usage-id (merge usage { distributed: true }))
    
    ;; Update song total
    (map-set songs (get song-id usage)
      (merge song { total-earned: (+ (get total-earned song) (get revenue usage)) })
    )
    
    (var-set total-royalties (+ (var-get total-royalties) (get revenue usage)))
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-song (song-id uint))
  (ok (unwrap! (map-get? songs song-id) err-not-found))
)

(define-read-only (get-usage (usage-id uint))
  (ok (unwrap! (map-get? song-usage usage-id) err-not-found))
)

(define-read-only (get-creator-earnings (song-id uint) (creator principal))
  (ok (default-to u0 (map-get? creator-earnings { song-id: song-id, creator: creator })))
)

(define-read-only (get-stats)
  (ok {
    total-songs: (var-get song-nonce),
    total-usages: (var-get usage-nonce),
    total-royalties: (var-get total-royalties)
  })
)

;; Private Functions

(define-private (get-split (creator { holder: principal, split: uint }))
  (get split creator)
)

(define-private (distribute-to-creators
  (creators (list 10 { holder: principal, split: uint }))
  (song-id uint)
  (total-revenue uint)
)
  (ok (fold distribute-to-creator-fold creators { song-id: song-id, revenue: total-revenue }))
)

(define-private (distribute-to-creator-fold
  (creator { holder: principal, split: uint })
  (ctx { song-id: uint, revenue: uint })
)
  (let
    (
      (amount (/ (* (get revenue ctx) (get split creator)) u100))
      (current-earnings (default-to u0 (map-get? creator-earnings { song-id: (get song-id ctx), creator: (get holder creator) })))
    )
    (begin
      (unwrap-panic (as-contract (stx-transfer? amount tx-sender (get holder creator))))
      (map-set creator-earnings { song-id: (get song-id ctx), creator: (get holder creator) }
        (+ current-earnings amount)
      )
      ctx
    )
  )
)
