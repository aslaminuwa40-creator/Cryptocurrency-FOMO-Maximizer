;; title: reddit-sentiment-panic-detector
;; version: 1.0.0
;; summary: Aggregates community sentiment and exposes a max-euphoria trigger
;; description: A playful detector for market FOMO. Users submit bounded
;;              observations. The contract computes a weighted euphoria level
;;              in [0,100] (ints) and allows recording a trigger when the level
;;              meets a configurable threshold. No traits and no cross-calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-SCORE-OUT-OF-BOUNDS u100)
(define-constant ERR-WEIGHT-OUT-OF-BOUNDS u101)
(define-constant ERR-NO-TRIGGER u102)
(define-constant ERR-UNAUTHORIZED u103)
(define-constant ERR-ALREADY-INIT u104)

;; Score bounds as ints
(define-constant MIN-SCORE -100)
(define-constant MAX-SCORE 100)

;; Default threshold (int in [0,100])
(define-constant DEFAULT-THRESHOLD 70)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; optional contract owner; can be set once via (initialize)
(define-data-var owner (optional principal) none)

;; Weighted positive sum and total weight (all ints)
(define-data-var total-positive int 0)
(define-data-var total-weight int 0)

;; Configurable threshold (int)
(define-data-var threshold int DEFAULT-THRESHOLD)

;; sequential observation id
(define-data-var next-id uint u0)

;; last trigger height to prevent duplicate triggers in the same block
(define-data-var last-trigger-height (optional uint) none)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-map observations
  { id: uint }
  { score: int, weight: int, ts: uint, submitter: principal })

(define-map watcher-stats
  { who: principal }
  { submitted: uint, last-ts: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (clamp-score (s int))
  (if (> s MAX-SCORE)
      MAX-SCORE
      (if (< s MIN-SCORE)
          MIN-SCORE
          s)))

(define-private (as-positive (s int))
  (if (> s 0) s 0))

(define-private (is-owner (p principal))
  (let ((o (var-get owner)))
    (match o own (is-eq own p) false)))

(define-data-var clock uint u0)

(define-private (bump-clock)
  (let ((c (var-get clock)))
    (begin (var-set clock (+ c u1)) (+ c u1))))

(define-private (inc-submitter (p principal))
  (let ((row (map-get? watcher-stats { who: p })))
    (match row
      r
      (begin
(map-set watcher-stats { who: p }
          { submitted: (+ (get submitted r) u1),
last-ts: (bump-clock) })
        true)
      (begin
        (map-insert watcher-stats { who: p }
{ submitted: u1, last-ts: (bump-clock) })
        true))))

(define-private (compute-euphoria (tp int) (tw int))
  ;; returns int in [0,100]
  (if (<= tw 0)
      0
      (let ((avg (/ tp tw)))
        (if (< avg 0)
            0
            (if (> avg 100)
                100
                avg)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public/Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (initialize)
  (let ((o (var-get owner)))
    (if (is-some o)
        (err ERR-ALREADY-INIT)
        (begin
          (var-set owner (some tx-sender))
          (ok true)))))

(define-public (set-threshold (new int))
  (begin
    (if (not (is-owner tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (or (< new 0) (> new 100))
            (err ERR-WEIGHT-OUT-OF-BOUNDS)
            (begin (var-set threshold new) (ok new))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Submission and trigger workflow
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (submit-observation (score int) (weight int))
  (let ((s (clamp-score score)))
    (if (or (<= weight 0) (> weight 100000))
        (err ERR-WEIGHT-OUT-OF-BOUNDS)
(let (
              (pos (as-positive s))
              (tp (var-get total-positive))
              (tw (var-get total-weight))
              (nid (var-get next-id))
              (ts (bump-clock)))
          (begin
            ;; persist observation
            (map-insert observations { id: nid }
              { score: s, weight: weight, ts: ts, submitter: tx-sender })
            ;; update aggregates
            (var-set total-positive (+ tp (* pos weight)))
            (var-set total-weight (+ tw weight))
            ;; bump id and stats
            (var-set next-id (+ nid u1))
            (inc-submitter tx-sender)
            (ok true))))))

(define-read-only (get-euphoria)
  (let ((tp (var-get total-positive))
        (tw (var-get total-weight)))
    (compute-euphoria tp tw)))

(define-read-only (get-threshold) (var-get threshold))

(define-read-only (should-trigger)
(let ((cur (get-euphoria))
        (th (var-get threshold))
        (lh (var-get last-trigger-height))
        (bh (var-get clock)))
    (and (>= cur th)
         (or (is-none lh)
             (let ((h (unwrap! lh false)))
               (> bh h))))))

(define-public (record-trigger)
  (let ((ok-to (should-trigger)))
    (if ok-to
        (begin
(var-set last-trigger-height (some (bump-clock)))
          (ok true))
        (err ERR-NO-TRIGGER))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views and inspectors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-last-trigger-height)
  (var-get last-trigger-height))

(define-read-only (get-next-id)
  (var-get next-id))

(define-read-only (get-submitter-stats (who principal))
  (map-get? watcher-stats { who: who }))

(define-read-only (get-observation (id uint))
  (map-get? observations { id: id }))

(define-read-only (get-aggregate)
{ total-positive: (var-get total-positive),
    total-weight: (var-get total-weight) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Additional helpers to maintain clarity and testability
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (is-initialized)
  (is-some (var-get owner)))

(define-read-only (bounds)
  { min: MIN-SCORE, max: MAX-SCORE })
