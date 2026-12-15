;; A macro named `defstruct` would be read as a struct declaration at top level.
(defmacro (defstruct [name : Expr]
  [k : Expr]) : Decls
  `(define (,name) : i64
    42))

(define (main) : i64
  42)