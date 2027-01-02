(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit 0) as a)
(import (emit 18446744073709551616) as b)

(define (main) : i64
  (b.answer))