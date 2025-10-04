;; title: influencer-shill-authenticity-validator
;; version: 1.0.0
;; summary: Validates influencers based on exactly three lambo-photo attestations
;; description: A whimsical validator. Influencers are principals. Attesters
;;              can submit one proof each. If an influencer has exactly three
;;              "lambo" proofs, they are considered authentic. No traits and
;;              no cross-contract calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-REGISTERED u200)
(define-constant ERR-ALREADY-ATTESTED u201)
(define-constant ERR-BAD-PROOF u202)

(define-constant AUTHENTIC-COUNT u3)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data structures
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-map influencers
  { who: principal }
  { registered: bool, lambo-count: uint, total-proofs: uint, created-at: uint })

(define-map attestations
  { influencer: principal, attester: principal }
  { is-lambo: bool, proof-hash: (buff 32), ts: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var clock uint u0)

(define-private (bump-clock)
  (let ((c (var-get clock)))
    (begin (var-set clock (+ c u1)) (+ c u1))))

(define-private (influencer-exists (inf principal))
  (is-some (map-get? influencers { who: inf })))

(define-private (ensure-registered (inf principal))
  (let ((row (map-get? influencers { who: inf })))
    (match row r (ok r) (err ERR-NOT-REGISTERED))))

(define-private (attestation-exists (inf principal) (att principal))
  (is-some (map-get? attestations { influencer: inf, attester: att })))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (register-influencer (inf principal))
  (if (influencer-exists inf)
      (ok false)
      (begin
        (map-insert influencers { who: inf }
          { registered: true,
            lambo-count: u0,
            total-proofs: u0,
created-at: (bump-clock) })
        (ok true))))

(define-public (submit-proof (inf principal) (proof-hash (buff 32)) (is-lambo bool))
  (match (ensure-registered inf) row
    (begin
      (if (attestation-exists inf tx-sender)
          (err ERR-ALREADY-ATTESTED)
          (begin
            (map-insert attestations { influencer: inf, attester: tx-sender }
              { is-lambo: is-lambo, proof-hash: proof-hash, ts: (bump-clock) })
            (let ((new-lambo (+ (get lambo-count row) (if is-lambo u1 u0)))
                  (new-total (+ (get total-proofs row) u1)))
              (map-set influencers { who: inf }
                { registered: true,
                  lambo-count: new-lambo,
                  total-proofs: new-total,
                  created-at: (get created-at row) })
              (ok true)))))
    e (err ERR-NOT-REGISTERED)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (is-authentic (inf principal))
  (let ((row (map-get? influencers { who: inf })))
    (match row r
      (is-eq (get lambo-count r) AUTHENTIC-COUNT)
      false)))

(define-read-only (get-influencer (inf principal))
  (map-get? influencers { who: inf }))

(define-read-only (get-attestation (inf principal) (att principal))
  (map-get? attestations { influencer: inf, attester: att }))

(define-read-only (get-lambo-count (inf principal))
  (let ((row (map-get? influencers { who: inf })))
    (match row r (get lambo-count r) u0)))

(define-read-only (get-proof-count (inf principal))
  (let ((row (map-get? influencers { who: inf })))
    (match row r (get total-proofs r) u0)))

(define-read-only (get-stats (inf principal))
  (let ((row (map-get? influencers { who: inf })))
    (match row r
      { lambo: (get lambo-count r),
        proofs: (get total-proofs r),
        created: (get created-at r),
        authentic: (is-eq (get lambo-count r) AUTHENTIC-COUNT) }
      { lambo: u0, proofs: u0, created: u0, authentic: false })))

(define-read-only (is-registered (inf principal))
  (influencer-exists inf))

(define-read-only (auth-target) AUTHENTIC-COUNT)
