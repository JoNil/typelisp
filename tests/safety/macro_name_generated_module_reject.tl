;; A generated module is reported at the import that makes it.
(defmacro (maker [T : type]) : Module
  `(begin
    (module generated.macro_name_maker)
    (define (and [a : ,T]) : ,T
      a)))

(import (maker i64) as made)

(define (main) : i64
  1)