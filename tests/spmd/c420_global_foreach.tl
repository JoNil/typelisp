;; Control for #12105: an ordinary module global named like the masked foreach
;; index is not the index. Scalar exits 77; SIMD rejects E0711.
(define g : i64
  77)

(define (f [a : (&mut (Slice i64))]) : unit
  (foreach
    ([x : i64 0 8])
    (if (< x 5)
      (set! (array-ref a x) g)
      (set! (array-ref a x) 0))))

(define (main) : i64
  (let
    [a (make-array i64 8)]
    (f (&mut a))
    (array-ref a 1)))