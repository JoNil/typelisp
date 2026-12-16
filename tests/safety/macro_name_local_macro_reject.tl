;; A function and a macro of one module cannot share a name.
(defmacro (add-one [a : i64]) : i64
  `(+ ,a 1))

(define (add-one [a : i64]) : i64
  42)

(define (main) : i64
  (add-one 1))