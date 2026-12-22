(import provider)
(import (provider.make-family "\n__typelisp_default_alias_x") as sib)
(import dep)

(define (main) : i64
  (+ (sib.keep) (dep.answer)))