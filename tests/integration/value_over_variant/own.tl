(import enums)

;; lint-allow: global-name-case -- spells a variant
(define C : enums.Op
  (enums.Op.A 5))

;; lint-allow: function-name-case -- spells a variant
(define (A [n : i64]) : enums.Op
  (enums.Op.A (+ n 10)))

(define (run) : i64
  (let
    [c C]
    [a (A 1)]
    (+ (enums.score c) (enums.score a))))