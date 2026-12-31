;; An error in a helper of an SPMD body that comes before it is reported for that
;; body, with the call, and for the helper on its own.
(defstruct P
  (a i64)
  (b i64))

(define (fill [p : P] [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref out i) (scaled p i))))

(define (scaled [p : P] [x : i64]) : i64
  (+
    (* p.a x)
    (if p.b
      1
      2)))

(define (main) : i64
  0)