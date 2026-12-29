;; A macro emitting a bare extern declaration in a generated Module is rejected.
(defmacro (make-bare-mod) : Module
  `(begin
    (module generated.bare_extern)
    (extern (f [x : i64]) : i64)))

(import (make-bare-mod) as gen)

(define (main) : i64
  0)