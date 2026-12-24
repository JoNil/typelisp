;; A selected import may take the helper's own name (#12877).
(import user.string.append as string-append)

(defmacro (size) : i64
  (expr-int (string-length (string-append "a" "b"))))

(define (main) : i64
  (size))