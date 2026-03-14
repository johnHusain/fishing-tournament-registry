;; title: fishing_tournament_registry
;; version: 1.0.0
;; summary: Smart contract for Fishing Tournament Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-TOURNAMENT-EXISTS u409)
(define-constant ERR-NOT-REGISTERED u403)

(define-data-var next-tournament-id uint u1)
(define-data-var tournament-count uint u0)

(define-map tournaments
  { tournament-id: uint }
  {
    name: (string-ascii 100),
    organizer: principal,
    location: (string-ascii 100),
    max-participants: uint,
    entry-fee: uint,
    start-block: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map tournament-participants
  { tournament-id: uint, participant: principal }
  {
    registered-at: uint,
    catch-weight: uint,
    fish-count: uint
  }
)

(define-map participant-count
  { tournament-id: uint }
  { count: uint }
)

(define-public (create-tournament (name (string-ascii 100)) (location (string-ascii 100)) (max-participants uint) (entry-fee uint) (start-block uint))
  (let ((tournament-id (var-get next-tournament-id)))
    (if (and (> max-participants u0) (> entry-fee u0))
      (begin
        (map-set tournaments
          { tournament-id: tournament-id }
          {
            name: name,
            organizer: tx-sender,
            location: location,
            max-participants: max-participants,
            entry-fee: entry-fee,
            start-block: start-block,
            status: "active",
            created-at: burn-block-height
          }
        )
        (map-set participant-count
          { tournament-id: tournament-id }
          { count: u0 }
        )
        (var-set next-tournament-id (+ tournament-id u1))
        (var-set tournament-count (+ (var-get tournament-count) u1))
        (ok tournament-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (register-participant (tournament-id uint))
  (let ((tournament (map-get? tournaments { tournament-id: tournament-id }))
        (current-count (map-get? participant-count { tournament-id: tournament-id })))
    (if (is-some tournament)
      (if (is-some current-count)
        (let ((count-data (unwrap-panic current-count)))
          (if (< (get count count-data) (get max-participants (unwrap-panic tournament)))
            (begin
              (map-set tournament-participants
                { tournament-id: tournament-id, participant: tx-sender }
                {
                  registered-at: burn-block-height,
                  catch-weight: u0,
                  fish-count: u0
                }
              )
              (map-set participant-count
                { tournament-id: tournament-id }
                { count: (+ (get count count-data) u1) }
              )
              (ok true)
            )
            (err ERR-INVALID-INPUT)
          )
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-catch (tournament-id uint) (fish-count uint) (catch-weight uint))
  (let ((participant (map-get? tournament-participants { tournament-id: tournament-id, participant: tx-sender })))
    (if (is-some participant)
      (begin
        (map-set tournament-participants
          { tournament-id: tournament-id, participant: tx-sender }
          {
            registered-at: (get registered-at (unwrap-panic participant)),
            catch-weight: catch-weight,
            fish-count: fish-count
          }
        )
        (ok true)
      )
      (err ERR-NOT-REGISTERED)
    )
  )
)

(define-public (close-tournament (tournament-id uint))
  (let ((tournament (map-get? tournaments { tournament-id: tournament-id })))
    (if (is-some tournament)
      (if (is-eq (get organizer (unwrap-panic tournament)) tx-sender)
        (begin
          (map-set tournaments
            { tournament-id: tournament-id }
            (merge (unwrap-panic tournament) { status: "closed" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-tournament (tournament-id uint))
  (map-get? tournaments { tournament-id: tournament-id })
)

(define-read-only (get-participant (tournament-id uint) (participant principal))
  (map-get? tournament-participants { tournament-id: tournament-id, participant: participant })
)

(define-read-only (get-tournament-participant-count (tournament-id uint))
  (map-get? participant-count { tournament-id: tournament-id })
)
