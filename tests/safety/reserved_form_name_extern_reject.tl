;; `(neg 7)` always negates, so an extern of that name could never be called.
(extern (neg [a : i64]) : i64)

(define (main) : i64
  (+ 100 (neg 7)))