(defmacro (make [name : Expr]) : Decls
  `(define (,name) : i64
    21))

(define (twice [a : i64]) : i64
  (* a 2))