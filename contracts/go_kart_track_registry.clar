;; title: go_kart_track_registry
;; version: 1.0.0
;; summary: Smart contract for Go Kart Track Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map tracks
  { track-id: uint }
  { owner: principal, name: (string-ascii 100), location: (string-ascii 200), capacity: uint, created-at: uint, is-active: bool }
)

(define-map track-ratings
  { track-id: uint, rater: principal }
  { rating: uint, review: (string-ascii 500) }
)

(define-data-var next-track-id uint u1)
(define-data-var total-tracks uint u0)

(define-public (register-track (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint))
  (let ((track-id (var-get next-track-id)))
    (if (and (> (len name) u0) (> capacity u0))
      (begin
        (map-set tracks
          { track-id: track-id }
          { owner: tx-sender, name: name, location: location, capacity: capacity, created-at: burn-block-height, is-active: true }
        )
        (var-set next-track-id (+ track-id u1))
        (var-set total-tracks (+ (var-get total-tracks) u1))
        (ok track-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (deactivate-track (track-id uint))
  (let ((track (map-get? tracks { track-id: track-id })))
    (match track
      track-data
        (if (is-eq (get owner track-data) tx-sender)
          (begin
            (map-set tracks
              { track-id: track-id }
              (merge track-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-track (track-id uint) (rating uint) (review (string-ascii 500)))
  (let ((track (map-get? tracks { track-id: track-id })))
    (match track
      track-data
        (if (and (>= rating u1) (<= rating u5) (get is-active track-data))
          (begin
            (map-set track-ratings
              { track-id: track-id, rater: tx-sender }
              { rating: rating, review: review }
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-capacity (track-id uint) (new-capacity uint))
  (let ((track (map-get? tracks { track-id: track-id })))
    (match track
      track-data
        (if (is-eq (get owner track-data) tx-sender)
          (begin
            (map-set tracks
              { track-id: track-id }
              (merge track-data { capacity: new-capacity })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-track (track-id uint))
  (map-get? tracks { track-id: track-id })
)

(define-read-only (get-track-rating (track-id uint) (rater principal))
  (map-get? track-ratings { track-id: track-id, rater: rater })
)

(define-read-only (get-total-tracks)
  (ok (var-get total-tracks))
)
