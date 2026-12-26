;; Nor does a bare name a wildcard import binds (#12877).
(import user.string.*)

(defmacro (size) : i64
  (expr-int (string-length (append "a" "b"))))

(define (main) : i64
  (size))