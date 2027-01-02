;; Integer sums whose value adds something from outside the loop, sums that read through
;; an index array, and shift counts out of range. Each sum is compared with a plain loop.
(import stdlib.iterator)

(define (sum-offset [xs : (& (Slice i32))] [start : i64] [end : i64] [r : i32]) : i32
  (spmd-reduce sum ([i : i64 start end]) r (+ (array-ref xs i) r)))

(define (sum-shadowed
  [xs : (& (Slice i64))]
  [start : i64]
  [end : i64]
  [r : i64]) : i64
  (spmd-reduce
    sum
    ([i : i64 start end])
    0
    (+
      (let
        [r : i64 9]
        (+ (array-ref xs i) r))
      r)))

(define (sum-gathered
  [xs : (& (Slice f32))]
  [at : (& (Slice i64))]
  [start : i64]
  [end : i64]) : f32
  (spmd-reduce
    sum
    ([i : i64 start end])
    (cast 0.0 : f32)
    (array-ref xs (array-ref at i))))

(define (sum-shifted [xs : (& (Slice i64))] [by : (& (Slice i64))] [end : i64]) : i64
  (spmd-reduce sum ([i : i64 0 end]) 0 (shl (array-ref xs i) (array-ref by i))))

;; The element that the index array leads to is checked, but not used.
(define (sum-checked
  [xs : (& (Slice i64))]
  [floats : (& (Slice f32))]
  [at : (& (Slice i64))]
  [end : i64]) : i64
  (spmd-reduce
    sum
    ([i : i64 0 end])
    0
    (let
      [x : i64 (array-ref xs i)]
      [_unused : f32 (array-ref floats (array-ref at i))]
      x)))

(define (main) : i64
  (let
    [narrow (make-array i32 100)]
    [wide (make-array i64 100)]
    [floats (make-array f32 100)]
    [at (make-array i64 100)]
    [by (make-array i64 100)]
    [result : i64 42]
    (for [i (iterator.range 0 100)]
      (set! (array-ref narrow i) (cast (* i 98765431) : i32))
      (set! (array-ref wide i) (* i 1234567890123))
      (set! (array-ref floats i) (cast i : f32))
      (set! (array-ref at i) (% (* i 37) 100))
      (set! (array-ref by i) (% i 64)))
    (for [start (iterator.range 0 3)]
      ;; The first range is empty and runs backwards.
      (for [end (iterator.range -1 99)]
        (let
          [r : i32 (cast 2000000011 : i32)]
          [n : i32 r]
          [w : i64 0]
          [f : f32 (cast 0.0 : f32)]
          (for [i (iterator.range start end)]
            (set! n (+ n (+ (array-ref narrow i) r)))
            (set! w (+ w (+ (array-ref wide i) 1009)))
            (set! f (+ f (array-ref floats (array-ref at i)))))
          (when (!= (sum-offset (& narrow) start end r) n) (set! result 1))
          (when (!= (sum-shadowed (& wide) start end 1000) w) (set! result 2))
          (when
            (!= (sum-gathered (& floats) (& at) start end) f)
            (set! result 3)))))
    (let
      [s : i64 0]
      (for [i (iterator.range 0 90)]
        (set! s (+ s (shl (array-ref wide i) (array-ref by i)))))
      (when (= (cfg trap-shift 1 0) 1) (set! (array-ref by 77) 64))
      (when (!= (sum-shifted (& wide) (& by) 90) s) (set! result 4)))
    (let
      [s : i64 0]
      (for [i (iterator.range 0 90)]
        (set! s (+ s (array-ref wide i))))
      (when (= (cfg trap-index 1 0) 1) (set! (array-ref at 77) 100))
      (when (!= (sum-checked (& wide) (& floats) (& at) 90) s) (set! result 5)))
    result))