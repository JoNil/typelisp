;; This module's own `same` shadows the macro a flat generated import brings
;; in, so it is accepted (SPEC 4.4). Both return their argument.
(defmacro (generate [T : type]) : Module
  `(begin
    (module generated.same)
    (defmacro (same [a : i64]) : i64
      a)))

(import (generate i64))

(define (same [a : i64]) : i64
  a)

(define (main) : i64
  (same 42))