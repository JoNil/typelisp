;; Two declarations of one name conflict beside a stdlib module only a macro loads.
(defmacro (scope) : Module
  `(begin
    (module generated.neg_duplicate)
    (import stdlib.hash.*)
    (define (modulus) : i64
      1)
    (define (modulus) : i64
      2)))

(import (scope) as s)

(define (main) : i64
  (s.modulus))