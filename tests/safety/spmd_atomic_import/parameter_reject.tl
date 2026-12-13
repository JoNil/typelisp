;: A parameter that shadows an imported atomic operation is an ordinary call.
(import stdlib.atomic.*)

(define (main
  [atomic-i64-load : (-> i64 i64 i64)]
  [out : (&mut (Slice i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref out i) (atomic-i64-load i 1))))