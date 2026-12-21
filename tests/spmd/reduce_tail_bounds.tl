;; #12350: contiguous spmd-reduce tails keep the actual ArrayRef index
;; location, index and length for dynamic arrays and borrowed slices. Valid
;; reductions, including partial SIMD tails, still sum exactly.
(define (reduce-dynamic-sum
  [xs : (& xs (__tl_dyn-array i64))]
  [n : i64]
  [seed : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) seed (array-ref xs i)))

(define (reduce-slice-sum [xs : (& xs (Slice i64))] [n : i64] [seed : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) seed (array-ref xs i)))

(define (reduce-dynamic-offset-sum
  [xs : (& xs (__tl_dyn-array i64))]
  [n : i64]
  [seed : i64]
  [bias : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) seed (+ (array-ref xs i) bias)))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [i : i64 0]
    (while (< i 19)
      (set! (array-ref xs i) (+ i 1))
      (+= i 1))
    (when
      (= (cfg trap-dynamic 1 0) 1)
      (begin
        (reduce-dynamic-sum (& xs) 20 0)
        (return 1)))
    (when
      (= (cfg trap-slice 1 0) 1)
      (begin
        (reduce-slice-sum (slice-view xs 0 19) 20 0)
        (return 2)))
    (let
      [n : i64 0]
      (while (<= n 19)
        (let
          [expected-base : i64 (/ (* n (+ n 1)) 2)]
          (when
            (!= (reduce-dynamic-sum (& xs) n 7) (+ expected-base 7))
            (return 3))
          (when
            (!=
              (reduce-slice-sum (slice-view xs 0 19) n 11)
              (+ expected-base 11))
            (return 4))
          (when
            (!=
              (reduce-dynamic-offset-sum (& xs) n 13 5)
              (+ (+ expected-base 13) (* n 5)))
            (return 5)))
        (+= n 1))
      42)))