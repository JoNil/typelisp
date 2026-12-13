;; A generated function cannot take a built-in form's name either.
(defmacro (emit [name : Expr]) : Decls
  `(define (,name [a : i64]) : i64
    (- a 10)))

(emit neg)

(define (main) : i64
  (+ 100 (neg 7)))