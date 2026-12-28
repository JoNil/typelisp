(import lec_um)
(import lec_gm)

;; A later expansion may import the same names flat (SPEC 3.7).
(defmacro (shadow) : Decls
  `(import (lec_gm.other)))

(lec_um.forwarded)

(shadow)

(define (main) : i64
  (go))