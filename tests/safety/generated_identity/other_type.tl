(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i8
      ,n)))

(import (emit (+ 2 2)) as a)

(define (main) : i64
  (cast (a.answer) : i64))