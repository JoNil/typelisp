;; A local binding shadowing a helper module alias is refused at expansion time.
(import stdlib.string)

(defmacro (size [string : Expr]) : i64
  (expr-int (string-length (string.append 1 2))))

(define (main) : i64
  (size 1))