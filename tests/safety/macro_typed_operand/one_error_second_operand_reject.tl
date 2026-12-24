;; One error in the second of two operands.
(defmacro (pair [a : i64] [b : i64]) : i64
  `(let
    [l ,a]
    [r ,b]
    1))

(define (main) : i64
  (pair 1 true))