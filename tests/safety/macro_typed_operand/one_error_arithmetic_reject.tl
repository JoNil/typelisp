;; One error inside an operand: a bool in a sum.
(defmacro (keep-i64 [v : i64]) : i64
  `(let
    [t : i64 ,v]
    t))

(define (main) : i64
  (keep-i64 (+ 1 true)))