;; Names that merely start with a declaration keyword remain macro names.
(defmacro (define-thing [name : Expr] [value : Expr]) : Decls
  `(define ,name : i64
    ,value))

(defmacro (testing [value : Expr]) : i64
  `(+ 40 ,value))

(define-thing answer 2)

(define (main) : i64
  (testing answer))