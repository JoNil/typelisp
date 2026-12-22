(import provider)
(import (provider.make-family "\n__typelisp_default_alias") as sib)
(import valid)

(define (cpuid [_a : i64] [_b : i64]) : i64
  0)

(define (xgetbv [_a : i64]) : i64
  0)

(define (main) : i64
  (+ (sib.keep) (valid.answer)))