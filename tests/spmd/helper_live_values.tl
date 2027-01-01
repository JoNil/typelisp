;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Varying values and lane masks that live across calls of out-of-line foreach
;; helpers, more of them than there are vector registers: each needs a frame slot
;; there. `model` computes one lane without helpers.
(define (mix [x : i64] [y : i64] [k : i64]) : i64
  (+ (+ (+ (+ (+ (+ (* x 3) y) 1) k) 2) (* y 5)) 4))

(define (pick-lane [x : i64] [y : i64] [k : i64]) : i64
  (if (= (bit-and x 3) k)
    (+ (+ (+ (+ x 1) 2) 3) k)
    (+ (+ (+ (+ y 4) 5) 6) x)))

;; A helper whose own values live across the calls it makes.
(define (nested [x : i64] [y : i64] [k : i64]) : i64
  (let
    [a : i64 (* x 7)]
    [b : i64 (+ y 9)]
    [c : i64 (- x y)]
    (if (= (bit-and x 1) 0)
      (+ (mix a b k) (+ a (+ b (* c (pick-lane x y k)))))
      (+ (pick-lane b a k) (- c (+ a b))))))

(define (step
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64]
  [k : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (let
        [x : i64 (array-ref a i)]
        [y : i64 (array-ref b i)]
        [v0 : i64 (+ x 1)]
        [v1 : i64 (* y 3)]
        [v2 : i64 (- x y)]
        [v3 : i64 (* x y)]
        [v4 : i64 (+ v0 v1)]
        [v5 : i64 (* v2 5)]
        [v6 : i64 (- v3 v0)]
        [v7 : i64 (+ v5 (* y 7))]
        [v8 : i64 (* v4 v4)]
        [v9 : i64 (- v7 v6)]
        [v10 : i64 (+ v8 y)]
        [v11 : i64 (* v9 3)]
        [v12 : i64 (- v10 x)]
        [v13 : i64 (+ v11 v2)]
        [m0 : bool (= (bit-and x 1) 0)]
        [m1 : bool (= (bit-and y 2) 0)]
        [m2 : bool (= (bit-and y 3) k)]
        [r0 : i64 (mix v0 v1 k)]
        [r1 : i64 (nested v2 r0 k)]
        [r2 : i64 (pick-lane r1 v3 k)]
        [s0 : i64
          (if m0
            (+ r0 v4)
            (- r1 v5))]
        [s1 : i64
          (if m1
            (* r2 v6)
            (+ s0 v7))]
        [s2 : i64
          (if m2
            (- s1 v8)
            (+ r2 v9))]
        [t : i64 (mix s2 v10 k)]
        (set!
          (array-ref out i)
          (+
            (if m0
              t
              s1)
            (+
              (if m1
                v11
                v12)
              (+
                (if m2
                  v13
                  v0)
                (+
                  (* v1 v2)
                  (+ v3 (+ v4 (+ v5 (+ v6 (+ v7 (+ v8 (+ v9 v10))))))))))))))))

(define (mix1 [x : i64] [y : i64] [k : i64]) : i64
  (+ (+ (* x 3) (* y 6)) (+ k 7)))

(define (pick1 [x : i64] [y : i64] [k : i64]) : i64
  (if (= (bit-and x 3) k)
    (+ x (+ k 6))
    (+ (+ x y) 15)))

(define (nested1 [x : i64] [y : i64] [k : i64]) : i64
  (let
    [a : i64 (* x 7)]
    [b : i64 (+ y 9)]
    [c : i64 (- x y)]
    (if (= (bit-and x 1) 0)
      (+ (mix1 a b k) (+ a (+ b (* c (pick1 x y k)))))
      (+ (pick1 b a k) (- c (+ a b))))))

(define (model [x : i64] [y : i64] [k : i64]) : i64
  (let
    [v0 : i64 (+ x 1)]
    [v1 : i64 (* y 3)]
    [v2 : i64 (- x y)]
    [v3 : i64 (* x y)]
    [v4 : i64 (+ v0 v1)]
    [v5 : i64 (* v2 5)]
    [v6 : i64 (- v3 v0)]
    [v7 : i64 (+ v5 (* y 7))]
    [v8 : i64 (* v4 v4)]
    [v9 : i64 (- v7 v6)]
    [v10 : i64 (+ v8 y)]
    [v11 : i64 (* v9 3)]
    [v12 : i64 (- v10 x)]
    [v13 : i64 (+ v11 v2)]
    [m0 : bool (= (bit-and x 1) 0)]
    [m1 : bool (= (bit-and y 2) 0)]
    [m2 : bool (= (bit-and y 3) k)]
    [r0 : i64 (mix1 v0 v1 k)]
    [r1 : i64 (nested1 v2 r0 k)]
    [r2 : i64 (pick1 r1 v3 k)]
    [s0 : i64
      (if m0
        (+ r0 v4)
        (- r1 v5))]
    [s1 : i64
      (if m1
        (* r2 v6)
        (+ s0 v7))]
    [s2 : i64
      (if m2
        (- s1 v8)
        (+ r2 v9))]
    [t : i64 (mix1 s2 v10 k)]
    (+
      (if m0
        t
        s1)
      (+
        (if m1
          v11
          v12)
        (+
          (if m2
            v13
            v0)
          (+ (* v1 v2) (+ v3 (+ v4 (+ v5 (+ v6 (+ v7 (+ v8 (+ v9 v10)))))))))))))

(define (main) : i64
  (let
    [a (make-array i64 37)]
    [b (make-array i64 37)]
    [out (make-array i64 37)]
    [i : i64 0]
    [k : i64 0]
    (while (< i 37)
      (set! (array-ref a i) (- (* i 11) 90))
      (set! (array-ref b i) (- 70 (* i 5)))
      (set! i (+ i 1)))
    (while (< k 4)
      (step (&mut out) (& a) (& b) 35 k)
      (set! i 0)
      (while (< i 35)
        (when
          (!= (array-ref out i) (model (array-ref a i) (array-ref b i) k))
          (return (+ 50 i)))
        (set! i (+ i 1)))
      (when (!= (array-ref out 35) 0) (return 2))
      (set! k (+ k 1)))
    42))