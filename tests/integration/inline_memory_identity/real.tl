;; The real operations, imported by the same names `ubuf` declares.
(import stdlib.atomic.*)
(import stdlib.iterator)

(define (fill [items : (& AtomicI64Buffer)] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (atomic-i64-store! items i (* i 10))))

(define (sum [items : (& AtomicI64Buffer)] [out : (&mut (Slice i64))] [n : i64]) : i64
  (let
    [total : i64 0]
    (foreach ([i : i64 0 n]) (set! (array-ref out i) (atomic-i64-load items i)))
    (for [i (iterator.range 0 n)]
      (+= total (array-ref out i)))
    total))