(define (h [n : i64]) : i64
  n)

(defmacro (make [name : Expr]) : Decls
  `(begin
    (define ,name
      (h true))))

(make g)

(define (f) : i64
  g)
