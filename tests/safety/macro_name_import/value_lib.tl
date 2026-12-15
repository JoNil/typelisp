;; A plain value may share the name of a macro of its own module.
(defmacro (foo) : i64
  `1)

(define foo : i64
  41)

(define (get) : i64
  (+ foo (foo)))