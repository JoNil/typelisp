(defmacro (emit [n : i64]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))

(import (emit (comptime (size-of (type i64)))) as first)
(import (emit (* 2 4)) as second)

(defmacro (install [_keys : i64 ...]) : Decls
  `(define (value) : i64
    26))

(install 0 8)

(install 0 (comptime (size-of (type i64))))

(define (main) : i64
  (+ (first.answer) (second.answer) (value)))