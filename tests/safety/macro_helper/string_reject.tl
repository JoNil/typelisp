;; A user module named `string` is not stdlib.string in a macro body (#12877).
(import user.string)

(defmacro (size) : i64
  (expr-int (string-length (string.append "a" "b"))))

(define (main) : i64
  (size))