;; A template cannot take a binder name from an operand.
(defmacro (with-seven [name : Expr] [v : i64]) : Expr
  `(let
    [,name 7]
    ,v))

(define (main) : i64
  (with-seven x (+ x 1)))