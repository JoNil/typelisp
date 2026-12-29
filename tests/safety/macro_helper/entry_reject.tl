;; An own function with a helper's name is what its bare call names, also where
;; only syntax arguments fit the helper (#12877).
(define (expr-not [a : i64]) : i64
  a)

(defmacro (size) : i64
  (expr-int (expr-not 1)))

(define (main) : i64
  (size))