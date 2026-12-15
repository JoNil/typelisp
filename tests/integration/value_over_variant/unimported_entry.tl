;; Another module's value of that name is not visible: these are variants.
(import enums.*)
(import shared)

(define (main) : i64
  (let
    [c C]
    [a (A 1)]
    (if (and (= (+ (score c) (score a)) 100) (= (score shared.C) 5))
      42
      1)))