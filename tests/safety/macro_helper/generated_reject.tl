;; A function another macro generates claims its name in a body that has already
;; run (#12877).
(defmacro (make [name : Expr]) : Decls
  `(define (,name [_a : String] [_b : String]) : String
    "user"))

(defmacro (size) : i64
  (expr-int (string-length (string-append "a" "b"))))

(define (before) : i64
  (size))

(make string-append)

(define (main) : i64
  (size))