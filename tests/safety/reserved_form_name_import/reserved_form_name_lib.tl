(define (sub-ten [x : i64]) : i64
  (- x 10))

(define (replace! [a : i64] [b : i64]) : i64
  (+ a b))

(defmacro (twice [value : Expr]) : i64
  `(+ ,value ,value))