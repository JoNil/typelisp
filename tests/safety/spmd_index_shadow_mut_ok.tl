;: Shadowing an SPMD loop index with a local let allows mutating the local.
(define (main) : i64
  (let
    [out1 : (Array i64 4) (make-array i64 4)]
    [grid : (Array i64 6) (make-array i64 6)]
    [scan-out : (Array i64 4) (make-array i64 4)]
    (foreach
      ([i : i64 0 4])
      (let
        [val : i64
          (let
            [i : i64 (+ i 10)]
            (set! i (+ i 1))
            i)]
        (set! (array-ref out1 i) val)))
    (foreach
      ([y : i64 0 2] [x : i64 0 3])
      (let
        [val : i64
          (let
            [y : i64 (* y 10)]
            [x : i64 (+ x 1)]
            (set! y (+ y 1))
            (set! x (+ x y))
            x)]
        (set! (array-ref grid (+ (* y 3) x)) val)))
    (spmd-scan
      sum
      ([i : i64 0 4] [acc : i64 0])
      (+ i 1)
      (let
        [val : i64
          (let
            [i : i64 acc]
            (set! i (+ i 2))
            i)]
        (set! (array-ref scan-out i) val)))
    (let
      [red : i64
        (spmd-reduce
          sum
          ([i : i64 0 4])
          0
          (let
            [i : i64 (+ i 1)]
            i))]
      [s1 : i64
        (+
          (+ (array-ref out1 0) (array-ref out1 1))
          (+ (array-ref out1 2) (array-ref out1 3)))]
      [s2 : i64
        (+
          (+ (array-ref grid 0) (array-ref grid 1))
          (+
            (+ (array-ref grid 2) (array-ref grid 3))
            (+ (array-ref grid 4) (array-ref grid 5))))]
      [s3 : i64
        (+
          (+ (array-ref scan-out 0) (array-ref scan-out 1))
          (+ (array-ref scan-out 2) (array-ref scan-out 3)))]
      (if (and (= s1 50) (= s2 48) (= s3 28) (= red 10))
        42
        1))))