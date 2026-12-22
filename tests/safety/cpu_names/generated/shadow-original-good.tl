(import provider)
(import (provider.make-family "__tl_default_boundary") as sib)
(import valid)

(define (cpuid [_a : i64] [_b : i64]) : i64
  0)

(define (xgetbv [_a : i64]) : i64
  0)

(define (main) : i64
  (+ (sib.keep) (valid.answer)))