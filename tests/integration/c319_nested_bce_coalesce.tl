;; Runtime fast-path & slow-path OOB/overflow regression test for c319:
;; 1. Nested counter-free BCE (binary-heap sift-down with 2*i+1 / 2*i+2 wrap fence).
;; 2. Constant BitAnd / unsigned Shr upper-bound BCE guards.
;; 3. Same-index parallel-slice min-len coalescing preserving exact first failing check.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define (nested-heap-sift!
  [keys : (&mut k (__tl_dyn-array i64))]
  [vals : (&mut v (__tl_dyn-array i64))]
  [rounds : i64]
  [heap-size : i64]) : i64
  (let
    [acc : i64 0]
    [r : i64 0]
    (while (< r rounds)
      (let
        [pos : i64 0]
        [done? : bool false]
        (while (and (< pos heap-size) (not done?))
          (let
            [left : i64 (+ (* pos 2) 1)]
            [right : i64 (+ (* pos 2) 2)]
            (if (>= left heap-size)
              (set! done? true)
              (let
                [best : i64 left]
                (when
                  (and
                    (< right heap-size)
                    (< (array-ref keys right) (array-ref keys best)))
                  (set! best right))
                (if (< (array-ref keys best) (array-ref keys pos))
                  (let
                    [tk : i64 (array-ref keys pos)]
                    [tv : i64 (array-ref vals pos)]
                    (set! (array-ref keys pos) (array-ref keys best))
                    (set! (array-ref vals pos) (array-ref vals best))
                    (set! (array-ref keys best) tk)
                    (set! (array-ref vals best) tv)
                    (set! pos best))
                  (set! done? true)))))))
      (+= acc (array-ref keys 0))
      (+= r 1))
    acc))

(define (mask-shift-sum
  [tab-a : (& a (__tl_dyn-array i64))]
  [tab-b : (& b (__tl_dyn-array i64))]
  [n : i64]
  [seed : u32]) : i64
  (let
    [acc : i64 0]
    [i : i64 0]
    [x : u32 seed]
    (while (< i n)
      (let
        [m : i64 (bit-and (cast x : i64) 31)]
        [s : i64 (cast (shr x (cast 27 : u32)) : i64)]
        (+= acc (+ (array-ref tab-a m) (array-ref tab-b s)))
        (set! x (+ (* x (cast 1664525 : u32)) (cast 1013904223 : u32)))
        (+= i 1)))
    acc))

(define (parallel-slice-sum
  [a : (& a (__tl_dyn-array i64))]
  [b : (& b (__tl_dyn-array i64))]
  [next : (& n (__tl_dyn-array i64))]
  [start : i64]
  [reps : i64]) : i64
  (let
    [acc : i64 0]
    [idx : i64 start]
    (while (>= idx 0)
      (let
        [va : i64 (array-ref a idx)]
        [vb : i64 (array-ref b idx)]
        [k : i64 0]
        (while (< k reps)
          (+= acc (+ va vb))
          (+= k 1))
        (set! idx (array-ref next idx))))
    acc))

(define (scaled-add-case-a
  [a : (& a (__tl_dyn-array i64))]
  [y0 : i64]
  [n : i64]) : i64
  (let
    [acc : i64 (array-ref a 0)]
    [y : i64 y0]
    [done? : bool false]
    (while (not done?)
      (let
        [x : i64 (* y 3)]
        (if (>= x 0)
          (let
            [z : i64 (+ x 1)]
            (if (< z n)
              (begin
                (+= acc (array-ref a z))
                (set! y z))
              (set! done? true)))
          (set! done? true))))
    acc))

(define (scaled-add-case-b
  [a : (& a (__tl_dyn-array i64))]
  [y0 : i64]
  [n : i64]) : i64
  (let
    [acc : i64 (array-ref a 0)]
    [y : i64 y0]
    (while (< y n)
      (let
        [x : i64 (* y 2)]
        (if (>= x 0)
          (let
            [z1 : i64 (+ x 1)]
            [z2 : i64 (+ x 2)]
            (if (< z2 n)
              (begin
                (when (< z1 n) (+= acc (array-ref a z1)))
                (+= acc (array-ref a z2))
                (set! y z2))
              (set! y n)))
          (set! y n))))
    acc))

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    (cond
      [(= mode 0)
        (let
          [hk : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          [hv : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          [ta : (__tl_dyn-array i64) (__tl_make-array i64 32)]
          [tb : (__tl_dyn-array i64) (__tl_make-array i64 32)]
          [ts : (__tl_dyn-array i64) (__tl_make-array i64 16)]
          [next : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          (for [i (iterator.range 0 8)]
            (set! (array-ref hk i) (- 8 i))
            (set! (array-ref hv i) (* i 10)))
          (for [i (iterator.range 0 32)]
            (set! (array-ref ta i) (+ i 1))
            (set! (array-ref tb i) (+ (* i 2) 1)))
          (for [i (iterator.range 0 16)]
            (set! (array-ref ts i) (+ i 3)))
          (set! (array-ref next 0) 2)
          (set! (array-ref next 2) 5)
          (set! (array-ref next 5) -1)
          (let
            [hsum : i64 (nested-heap-sift! (&mut hk) (&mut hv) 2 8)]
            [msum : i64 (mask-shift-sum (& ta) (& tb) 8 (cast 12345 : u32))]
            [ssum : i64 (mask-shift-sum (& ts) (& ts) 1 (cast 5 : u32))]
            [psum : i64 (parallel-slice-sum (& ta) (& tb) (& next) 0 2)]
            (if (and (> hsum 0) (> msum 0) (= ssum 11) (> psum 0))
              0
              1)))]
      [(= mode 1)
        (let
          [a : (__tl_dyn-array i64) (__tl_make-array i64 10)]
          [b : (__tl_dyn-array i64) (__tl_make-array i64 4)]
          [next : (__tl_dyn-array i64) (__tl_make-array i64 10)]
          (set! (array-ref next 0) 2)
          (set! (array-ref next 2) 5)
          (set! (array-ref next 5) -1)
          (parallel-slice-sum (& a) (& b) (& next) 0 2))]
      [(= mode 2)
        (let
          [a : (__tl_dyn-array i64) (__tl_make-array i64 4)]
          [b : (__tl_dyn-array i64) (__tl_make-array i64 10)]
          [next : (__tl_dyn-array i64) (__tl_make-array i64 10)]
          (set! (array-ref next 0) 2)
          (set! (array-ref next 2) 5)
          (set! (array-ref next 5) -1)
          (parallel-slice-sum (& a) (& b) (& next) 0 2))]
      [(= mode 3)
        (let
          [hk : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          [hv : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          (for [i (iterator.range 0 8)]
            (set! (array-ref hk i) (- 100 i)))
          ;; I64_MAX/2 + 1: must reject 2*i+2 fast path and trap cleanly on slow path.
          (nested-heap-sift! (&mut hk) (&mut hv) 1 4611686018427387904))]
      [(= mode 4)
        (let
          [ta : (__tl_dyn-array i64) (__tl_make-array i64 32)]
          [tb : (__tl_dyn-array i64) (__tl_make-array i64 8)]
          ;; (shr 0xffffffffu32 27) = 31 >= 8: must reject fast path and trap cleanly.
          (mask-shift-sum (& ta) (& tb) 2 (cast 4294967295 : u32)))]
      [(= mode 5)
        (let
          [a : (__tl_dyn-array i64) (__tl_make-array i64 16)]
          ;; 3 * -3074457345618258603 = I64_MAX >= 0, + 1 = I64_MIN < 10: must trap.
          (scaled-add-case-a (& a) -3074457345618258603 10))]
      [else
        (let
          [a : (__tl_dyn-array i64) (__tl_make-array i64 16)]
          ;; 2 * -4611686018427387905 = I64_MAX - 1 >= 0, + 2 = I64_MIN < 10: must trap.
          (scaled-add-case-b (& a) -4611686018427387905 10))])))