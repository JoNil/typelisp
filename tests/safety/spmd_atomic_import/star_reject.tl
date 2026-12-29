;: A star-imported extern spelled like an atomic operation is an ordinary call,
;: although the program also loads stdlib.atomic.
(import stdlib.atomic)
(import load.*)

(define (main [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (unsafe
        (atomic-i64-load i 1)))))