;; A helper let binder mutated by set! must not capture the caller foreach
;; index of the same name (#11707). Exit 42.
(define (bump [x : i64]) : i64
  (let
    [t : i64 x]
    (set! t (+ t 41))
    t))

(define (fill [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([t : i64 0 8]) (set! (array-ref out t) (bump t))))

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (fill (&mut out))
    (array-ref out 1)))