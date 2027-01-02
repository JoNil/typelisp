;; One value, but other syntax in the output: the literal takes its type from
;; its place and the computed operand keeps the parameter's.
(defmacro (emit [n : u8]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : u8
      ,n)))

(import (emit 44) as a)
(import (emit (+ (ann 200 : u8) (ann 100 : u8))) as b)

(define (main) : i64
  (if (= (cast (b.answer) : i64) 44)
    42
    13))