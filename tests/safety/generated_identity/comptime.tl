(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit 8) as first)

;; A memo hit still requires an ordinary, well-typed operand.
(import (emit (size-of (type i64))) as second)

(define (main) : i64
  (second.answer))