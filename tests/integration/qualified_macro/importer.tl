;; The entry module binds both of these spellings to other modules.
(import left as right)
(import right as left)

(defmacro (template-left) : Expr
  `(right.answer))

(defmacro (template-right) : Expr
  `(left.answer))

(define (call-left) : i64
  (right.answer))

(define (call-right) : i64
  (left.answer))