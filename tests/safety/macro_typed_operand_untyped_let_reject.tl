;; A String operand is checked even when the expansion binds it without a type.
(defmacro (keep [s : String]) : Expr
  `(let
    [t ,s]
    1))

(define (main) : i64
  (keep 5))