(defmacro (emit [n : u64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : u64
      ,n)))

(import (emit 18446744073709551615) as a)
(import (emit -1) as b)

(define (main) : i64
  (cast (b.answer) : i64))