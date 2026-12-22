;; A macro reading a module global named like a masked helper index parameter
;; must not read the parameter (#12105). Scalar exits 78; SIMD rejects E0711.
(define x : i64
  77)

(defmacro (read-global-x) : Expr
  `x)

(define (h [x : i64]) : i64
  (if (< x 5)
    (+ (read-global-x) x)
    0))

(define (f [a : (&mut (Slice i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref a i) (h i))))

(define (main) : i64
  (let
    [a (make-array i64 8)]
    (f (&mut a))
    (array-ref a 1)))