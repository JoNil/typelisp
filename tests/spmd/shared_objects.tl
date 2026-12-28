(import stdlib.iterator)

;; Two local arrays that are never alive together share frame bytes in a
;; function with vector code too (#12707). Exits 42.
(define (work [xs : (& (Slice i64))] [ys : (&mut (Slice i64))] [k : i64])
  (:cold) : i64
  (let
    [t : i64 0]
    (let
      [a : (Array i64 16) (array 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)]
      (for [i (iterator.range 0 16)]
        (set! (array-ref a i) (+ (array-ref a i) k)))
      (for [i (iterator.range 0 16)]
        (+= t (array-ref a (bit-and (+ i k) 15)))))
    (let
      [c : (Array i64 16) (array 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)]
      (for [i (iterator.range 0 16)]
        (set! (array-ref c i) (* (array-ref c i) k)))
      (for [i (iterator.range 0 16)]
        (+= t (array-ref c (bit-and (+ i k) 15)))))
    (foreach ([i : i64 0 19]) (set! (array-ref ys i) (+ (array-ref xs i) k)))
    t))

(define (main) : i64
  (let
    [xs : (Array i64 19) (make-array i64 19)]
    [ys : (Array i64 19) (make-array i64 19)]
    (for [i (iterator.range 0 19)]
      (set! (array-ref xs i) (* i i)))
    (when (!= (work (& xs) (&mut ys) 3) 592) (return 1))
    (for [i (iterator.range 0 19)]
      (when (!= (array-ref ys i) (+ (* i i) 3)) (return 2)))
    42))