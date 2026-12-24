(import lec_um)
(import lec_gm)

;; A type use takes the first flat import that has the name (#11232), so this
;; one comes before the template's.
(defmacro (shadow) : Decls
  `(import (lec_gm.other)))

(shadow)

(lec_um.typed)

(define (main) : i64
  (go))