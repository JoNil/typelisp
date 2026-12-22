;; A float literal is rejected by an i64 operand even where the result must be f64.
(defmacro (twice [v : i64]) : Expr
  `(+ ,v ,v))

(define (main) : i64
  (let
    [f : f64 (twice 1.5)]
    (cast f : i64)))