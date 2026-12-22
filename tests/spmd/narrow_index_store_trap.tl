;; #12533: a foreach store through (cast i : i8) goes negative at i = 128 and
;; must trap there in every backend mode instead of writing before the buffer.
(define (fill [out : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref out (cast i : i8)) (+ i 1))))

(define (main) : i64
  (let
    [before : (__tl_dyn-array i64) (__tl_make-array i64 400)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 400)]
    (fill (&mut out) 300)
    (array-ref before 0)))