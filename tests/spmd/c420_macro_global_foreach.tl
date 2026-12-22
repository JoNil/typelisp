;; A hygienic macro reading a module global named like the masked foreach
;; index must not read the index (#12105). Scalar exits 77; SIMD rejects E0711.
(define x : i64
  77)

(defmacro (read-global-x) : Expr
  `x)

(define (f [a : (&mut (Slice i64))]) : unit
  (foreach
    ([x : i64 0 8])
    (if (< x 5)
      (set! (array-ref a x) (read-global-x))
      (set! (array-ref a x) 0))))

(define (main) : i64
  (let
    [a (make-array i64 8)]
    (f (&mut a))
    (array-ref a 1)))