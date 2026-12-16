;; A generated macro hides a function of its module too.
(defmacro (make-macro) : Decls
  `(defmacro (add-one [a : i64]) : i64
    a))

(make-macro)

(define (add-one [a : i64]) : i64
  42)

(define (main) : i64
  (add-one 1))