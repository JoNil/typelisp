;; Inlining the two exits of magnitude must leave the full-gang counter
;; mutable for rotation. Compare every bit of an in-place update and both
;; margins through each width and the unrolled group boundary. Exit 42.
(import stdlib.iterator)
(import stdlib.math)

(define (magnitude [x : f64]) : f64
  (if (< x 0.0)
    (neg x)
    x))

(define (update
  [out : (&mut (Slice f64))]
  [input : (& (Slice f64))]
  [factor : f64]
  [end : i64]) : unit
  (let
    [weight (magnitude factor)]
    (foreach
      ([i : i64 0 end])
      (set!
        (array-ref out i)
        (+ (array-ref out i) (* weight (array-ref input i)))))))

(define (check [end : i64]) : bool
  (let
    [out (make-array f64 68)]
    [input (make-array f64 68)]
    [expected (make-array f64 68)]
    (for [i (iterator.range 0 68)]
      (let
        [x
          (match (% i 4)
            [0 (math.f64-from-bits 0x7ff8000000000031)]
            [1 -0.0]
            [2 -1.0]
            [_ (cast i : f64)])]
        [y
          (match (% i 4)
            [0 (math.f64-from-bits 0x7ff8000000000073)]
            [1 -0.0]
            [2 10.0]
            [_ (cast (+ i 1) : f64)])]
        (set! (array-ref out i) x)
        (set! (array-ref input i) y)
        (set!
          (array-ref expected i)
          (if (and (> i 0) (<= i end))
            (+ x (* 0.1 y))
            x))))
    (update
      (slice-mut-view out 1 (cfg short-output 17 67))
      (slice-view input 1 (cfg short-input 17 67))
      -0.1
      end)
    (for [i (iterator.range 0 68)]
      (unless
        (=
          (math.f64-to-bits (array-ref out i))
          (math.f64-to-bits (array-ref expected i)))
        (return false)))
    true))

(define (main) : i64
  (unless (and (check -9223372036854775808) (check -1)) (return 1))
  (for [n (iterator.range 0 66)]
    (unless (check n) (return 2)))
  42)