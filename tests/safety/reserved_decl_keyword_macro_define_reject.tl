;; A macro named `define` would be read as a value definition at top level.
(defmacro (define [name : Expr]
  [k : Expr]) : Decls
  `(define (,name) : i64
    42))

(define (main) : i64
  42)