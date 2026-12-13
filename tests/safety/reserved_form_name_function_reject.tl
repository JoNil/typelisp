;; `(neg 7)` always negates, so a function of that name could never be called.
(define (neg [a : i64])
  (:cold) : i64
  (- a 10))

(define (main) : i64
  (+ 100 (neg 7)))