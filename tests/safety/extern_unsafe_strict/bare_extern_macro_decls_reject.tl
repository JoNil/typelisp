;; A macro emitting a bare extern declaration in Decls is rejected.
(defmacro (declare-bare [name : Expr]) : Decls
  `(extern (,name [x : i64]) : i64))

(declare-bare f)

(define (main) : i64
  0)