(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit (+ 64 64)) as first)
(import (emit
  (cast
    (match 0
      [0 (shl 1 (ann 7 : i8))]
      [_ 0])
    : i64)) as second)
(import (emit (+ 100 28)) as third)

(define (main) : i64
  (if (= (+ (second.answer) (+ (first.answer) (third.answer))) 384)
    42
    13))