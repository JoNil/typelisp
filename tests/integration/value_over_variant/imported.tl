(import enums)
(import shared.*)

(define (run) : i64
  (let
    [c C]
    [a (A 1)]
    (+ (enums.score c) (enums.score a))))