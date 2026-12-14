;; The generated vector module imports this file again, and `status` declares an
;; identical enum first. A bare `Ok` or `Err` is still the expected enum's.
(import status)
(import stdlib.vector)

(defstruct Item
  (n i64))

(defenum Status
  (Ok)
  (Err i64))

(import (vector.vector Item core) as items)

(define (convert [value : status.Status]) : Status
  (match value
    [(Ok) (Ok)]
    [(Err n) (Err n)]))

(define (main) : i64
  (match (convert (status.failed))
    [(Ok) 1]
    [(Err n) n]))