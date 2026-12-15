;; A macro named `test` would be read as a test declaration at top level.
(defmacro (test [name : Expr] [k : Expr]) : Decls
  `(define (,name) : i64
    42))

(define (main) : i64
  42)