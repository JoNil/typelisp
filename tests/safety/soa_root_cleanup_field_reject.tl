(import stdlib.soa)
(import stdlib.io as io)

(defstruct Holder
  (:cleanup close-holder)
  (x f32)
  (fh io.FileHandle))

(import (soa.soa Holder) as bad_soa)

(define (main) : i64
  0)