(defmacro (emit-cast [n : i64]) : Module
  `(begin
    (module demo.computed)
    (define (answer) : i8
      (cast ,n : i8))))

(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.literal)
    (define (answer) : i8
      ,n)))

(import (emit-cast (+ 2 2)) as a)
(import (emit 4) as b)

(define (main) : i64
  (if (and (= (a.answer) 4) (= (b.answer) 4))
    42
    13))