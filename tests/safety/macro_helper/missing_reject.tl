;; The imported `string` has no `append`, and the stdlib's does not stand in (#12877).
(import user.bare as string)

(defmacro (size) : i64
  (expr-int (string-length (string.append "a" "b"))))

(define (main) : i64
  (size))