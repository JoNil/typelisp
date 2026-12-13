(define (value) : i64
  42)

(defmacro (answer) : Expr
  `42)

;; `left` defines neither of these.
(defmacro (sibling-macro) : Expr
  `(answer))

(defmacro (sibling-function) : Expr
  `(value))