;; A generated declaration is reported at the call that emits it.
(defmacro (make-holder [name : Expr]) : Decls
  `(defstruct ,name
    (a i64)))

(make-holder or)

(define (main) : i64
  1)