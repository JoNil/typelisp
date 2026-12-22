(import provider)
(import (provider.make-family "\n__typelisp_default_alias") as sib)
(import valid)

(define (main) : i64
  (+ (sib.keep) (valid.answer)))