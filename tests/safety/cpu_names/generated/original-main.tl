(import provider)
(import (provider.make-family "__tl_default_boundary") as sib)
(import dep)

(define (main) : i64
  (+ (sib.keep) (dep.answer)))