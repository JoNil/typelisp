(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit 42) as first)
(import (emit (ann 42 : i8)) as second)

(define (main) : i64
  (second.answer))