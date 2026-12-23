;; A name imported from a stdlib module only a macro loads cannot be redeclared.
(defmacro (scope) : Module
  `(begin
    (module generated.neg_shadow)
    (import stdlib.hash.*)
    (define (modulus) : i64
      1)))

(import (scope) as s)

(define (main) : i64
  (s.modulus))