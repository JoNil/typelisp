;; Control for #12105: an ordinary module global copied to a let read in an
;; unmasked foreach returns the global value. Exit 77 in every mode.
(define g : i64
  77)

(define (f [a : (&mut (Slice i64))]) : unit
  (let
    [g2 : i64 g]
    (foreach
      ([x : i64 0 8])
      (if (< x 5)
        (set! (array-ref a x) g2)
        (set! (array-ref a x) 0)))))

(define (main) : i64
  (let
    [a (make-array i64 8)]
    (f (&mut a))
    (array-ref a 1)))