;; Another macro's call in the body does not hide the head beside it.
(import user.string)

(defmacro (twice [a : Expr]) : i64
  `(* 2 ,a))

(defmacro (size) : i64
  (expr-int (+ (twice 3) (string-length (string.append "a" "b")))))

(define (main) : i64
  (size))