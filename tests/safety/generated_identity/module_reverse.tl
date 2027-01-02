(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit
  (cast
    (match 0
      [0 (shl 1 (ann 7 : i8))]
      [_ 0])
    : i64)) as second)
(import (emit -128) as first)

(define (main) : i64
  (if (= (second.answer) 128)
    42
    13))