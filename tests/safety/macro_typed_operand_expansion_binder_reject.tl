;; A typed operand is checked in the caller scope, before the expansion binds `i`.
(defmacro (my-loop [name : Expr] [v : bool]) : Expr
  `(for [,name (iterator.range 0 3)]
    (when ,v unit)))

(import stdlib.iterator)

(define (main) : i64
  (begin
    (my-loop i (or (= i 1) (= i 2)))
    0))