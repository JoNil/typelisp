(import stdlib.io)
(import stdlib.string)

(define (mixed [xs : (& (Slice i64))] [i : i64]) : i64
  (let
    [a (array-ref xs (cast (+ i 1) : u64))]
    [b (array-ref xs i)]
    [c (array-ref xs (+ i 2))]
    (+ a (+ b c))))

(define (main) : i64
  (let
    [xs : (Array i64 3) (array 1 2 3)]
    [mode : i64 (string.>int (io.arg 1))]
    [i : i64 (string.>int (io.arg 2))]
    [u : u64 (cast i : u64)]
    [max : u64 (cast -1 : u64)]
    [half : u64 (shl (cast 1 : u64) 63)]
    (cond
      [(= mode 0) (array-ref xs u)]
      [(= mode 1) (array-ref xs max)]
      [(= mode 2)
        (set! (array-ref xs half) 4)
        0]
      [(= mode 3)
        (set! (array-ref xs u) 9)
        (array-ref xs 2)]
      [(= mode 4) (cast (string-ref "abc" max) : i64)]
      [(= mode 5) (cast (string-ref "abc" u) : i64)]
      [(= mode 6) (array-ref (slice-view xs 0 3) u)]
      [(= mode 7)
        (set! (array-ref (slice-mut-view xs 0 3) u) 7)
        (array-ref xs 2)]
      [(= mode 8) (array-ref xs -1)]
      [(= mode 9) (cast (string-ref "abc" i) : i64)]
      [(= mode 10) (mixed (& xs) i)]
      [(= mode 11) (replace! (array-ref xs u) 4)]
      [else
        (let
          [buf : (__tl_dyn-array i64) (__tl_make-array i64 3)]
          (set! (array-ref buf u) 1)
          (array-ref buf 0))])))