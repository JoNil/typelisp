(import stdlib.io)
(import stdlib.string)

(define (put [xs : (&mut (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (if (> v 0)
    (set! (array-ref xs (cast (+ i 9223372036854775807) : u64)) v)
    (set! (array-ref xs (+ i 9223372036854775807)) 1)))

(define (copy
  [dst : (&mut (__tl_dyn-array i64))]
  [src : (& (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]) : unit
  (if (> v 0)
    (set!
      (array-ref dst i)
      (array-ref src (cast (+ i 9223372036854775807) : u64)))
    (set! (array-ref dst i) (array-ref src (+ i 9223372036854775807)))))

(define (run
  [dst : (&mut (__tl_dyn-array i64))]
  [src : (& (__tl_dyn-array i64))]
  [write? : bool]
  [k : i64]) : unit
  (if write?
    (foreach ([i : i64 1 9]) (put dst i (+ i k)))
    (foreach ([i : i64 1 9]) (copy dst src i (+ i k)))))

(define (main) : i64
  (let
    [mode (string.>int (io.arg 1))]
    [k (string.>int (io.arg 2))]
    [u (cast k : u64)]
    [xs (array 1 2 3)]
    (cond
      [(= mode 0) (length (slice-view xs u 0))]
      [(= mode 1) (length (slice-view xs 1 u))]
      [(= mode 2) (length (slice-mut-view xs u 0))]
      [(= mode 3) (length (slice-mut-view xs 1 u))]
      [(= mode 4) (length (slice-view xs k (cast 0 : u64)))]
      [(= mode 5) (length (slice-mut-view xs (cast 1 : u64) k))]
      [else
        (let
          [a : (__tl_dyn-array i64) (__tl_make-array i64 9)]
          [b : (__tl_dyn-array i64) (__tl_make-array i64 9)]
          (run (&mut a) (& b) (= mode 6) k)
          (array-ref a 0))])))