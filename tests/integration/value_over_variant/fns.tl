;; Values and functions spelled like the variants of the enums that its
;; importers declare or name.
(defenum Res
  (Z)
  (Y i64)
  (W i64))

;; lint-allow: global-name-case -- spells a variant
(define C : Res
  (Res.W 7))

;; lint-allow: function-name-case -- spells a variant
(define (A [n : i64]) : Res
  (Res.Y n))

(define (score [r : Res]) : i64
  (match r
    [(Z) 0]
    [(Y n) n]
    [(W n) (+ n 10)]))

(define (borrowed-score [r : (& _ Res)]) : i64
  (match r
    [(Z) 0]
    [(Y n) n]
    [(W n) (+ n 10)]))