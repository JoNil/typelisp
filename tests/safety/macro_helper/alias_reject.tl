;; Nor does its alias make its `append` the stdlib's (#12877).
(import user.string as text)

(defmacro (size) : i64
  (expr-int (string-length (text.append "a" "b"))))

(define (main) : i64
  (size))