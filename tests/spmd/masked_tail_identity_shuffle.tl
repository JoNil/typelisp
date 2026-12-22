;; A shuffle that selects each lane's own slot returns that lane's value in every
;; gang, also in the one-lane tail of an SSE2 loop, whose lanes are not all slot
;; 0 (#12413). Exit 42, or the length that failed.
(import stdlib.iterator)

(define (fill
  [src : (& (__tl_dyn-array f32))]
  [out : (&mut (__tl_dyn-array f32))]
  [start : i64]
  [end : i64])
  (:cold) : unit
  (foreach
    ([i : i64 start end])
    (set!
      (array-ref out i)
      (spmd-shuffle (+ (array-ref src i) (cast 1.0 : f32)) (program-index)))))

(define (main) : i64
  (let
    [src : (__tl_dyn-array f32) (__tl_make-array f32 40)]
    (for [i (iterator.range 0 40)]
      (set! (array-ref src i) (cast i : f32)))
    (for [start (iterator.range 0 3)]
      (for [len (iterator.range 1 36)]
        (let
          [out : (__tl_dyn-array f32) (__tl_make-array f32 40)]
          (fill (& src) (&mut out) start (+ start len))
          (for [i (iterator.range start (+ start len))]
            (when (!= (array-ref out i) (cast (+ i 1) : f32)) (return len))))))
    42))