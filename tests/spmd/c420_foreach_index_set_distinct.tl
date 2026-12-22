;; Control for #11707: distinct helper let and foreach index names exit 42.
(define (bump [x : i64]) : i64
  (let
    [t : i64 x]
    (set! t (+ t 41))
    t))

(define (fill [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref out i) (bump i))))

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (fill (&mut out))
    (array-ref out 1)))