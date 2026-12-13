;; A call returns a two-word struct whose second word lives in the register the
;; backend borrows to stage the outgoing stack arguments (#11687).
(defstruct Pair
  (x i64)
  (y i64))

(define seen : i64
  1)

(define (note [k : i64]) : i64
  (set! seen (+ (* seen 31) (bit-and k 1048575)))
  seen)

(define (c0
  [a0 : i64]
  [_a1 : i64]
  [_a2 : i64]
  [a3 : i64]
  [_a4 : i64]
  [_a5 : i64]
  [_a6 : i64]) : Pair
  (let
    [h : i64 (* 3 a0)]
    (Pair h a3)))

(define (c1
  [a0 : Pair]
  [_a1 : i64]
  [_a2 : i64]
  [_a3 : i64]
  [_a4 : Pair]
  [_a5 : Pair]
  [_a6 : i64]
  [_a7 : Pair]
  [_a8 : Pair]
  [_a9 : Pair]
  [_a10 : Pair]
  [_a11 : Pair]
  [_a12 : i64]) : Pair
  (let
    [h : i64 1]
    (Pair h a0.x)))

(define (c2
  [_a0 : Pair]
  [_a1 : i64]
  [_a2 : Pair]
  [_a3 : i64]
  [_a4 : Pair]
  [_a5 : i64]
  [_a6 : i64]
  [_a7 : i64]
  [_a8 : i64]
  [_a9 : i64]
  [a10 : i64]
  [_a11 : i64]
  [_a12 : i64]) : Pair
  (let
    [h : i64 (+ 1 1)]
    (Pair h a10)))

(define (f0
  [p0 : Pair]
  [p1 : i64]
  [p2 : i64]
  [p3 : i64]
  [p4 : Pair]
  [p5 : i64]
  [p6 : i64]
  [p7 : i64]
  [p8 : i64]
  [p9 : Pair]
  [p10 : i64]
  [p11 : Pair])
  (:cold) : i64
  (let
    [v0 : Pair p9]
    [v1 : Pair p9]
    [v2 : Pair (c0 p7 v0.x 65 p3 22 8 p8)]
    [v4 : i64 1]
    [v5 : Pair (c0 p6 p9.x p7 v2.y p7 p8 p2)]
    [v6 : Pair
      (c1
        (Pair p7 p5)
        p2
        v1.x
        p3
        (Pair v0.x v5.x)
        p11
        17
        (Pair v1.x v1.y)
        v5
        v0
        (Pair p0.y 19)
        (Pair v5.x p2)
        v1.y)]
    [v7 : Pair (c0 v2.y v2.x p9.x p1 v0.y 6 p3)]
    [v8 : Pair
      (c1
        p11
        p6
        v0.x
        v2.x
        (Pair p6 50)
        v0
        p2
        p11
        p0
        (Pair v7.y p5)
        (Pair v7.y v4)
        p9
        v0.x)]
    [v9 : Pair (Pair p5 p3)]
    [v10 : Pair
      (c2 (Pair p10 v9.y) v8.y v8 26 p4 p2 v7.x v6.x v7.y p7 v4 p3 v9.x)]
    [v11 : i64 1]
    [v12 : Pair (c0 v1.y v1.y v10.x p2 p8 60 p3)]
    [v13 : Pair
      (c2
        v8
        v10.y
        (Pair v0.x 21)
        v12.x
        (Pair p3 v11)
        v7.x
        v8.y
        v10.y
        v5.x
        v11
        p4.y
        v4
        v2.x)]
    (begin
      (note p7)
      (note v13.y)
      (note v12.y)
      p9.x)))

(define (run0) : i64
  (f0
    (Pair 132 243)
    430
    95
    357
    (Pair 271 373)
    3
    324
    30
    262
    (Pair 177 98)
    342
    (Pair 422 24)))

(define (main) : i64
  (begin
    (run0)
    (if (= seen 70279)
      42
      1)))