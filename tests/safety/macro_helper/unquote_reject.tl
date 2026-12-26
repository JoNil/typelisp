;; A head inside an unquote is evaluated, however deep the template around it is.
(import user.string)

(defmacro (size [a : Expr]) : i64
  `(+
    ,a
    (let
      [x : i64 ,(expr-int (string-length (string.append "a" "b")))]
      x)))

(define (main) : i64
  (size 1))