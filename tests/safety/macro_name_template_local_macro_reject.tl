;; A macro of the same module hides a template too.
(defmacro (add-one [a : i64]) : i64
  `(+ ,a 1))

(define (add-one [comptime N : i64] [a : i64]) : i64
  N)

(define (main) : i64
  (add-one 1))