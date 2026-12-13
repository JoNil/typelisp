;; A call whose arguments and result home every register the backend may stage
;; its stack arguments through, so it borrows the result's own home (#11687).
(defstruct Pair
  (x i64)
  (y i64))

(define seen : i64
  1)

(define (tch [p : (&mut Pair)] [_k : i64]) : i64
  (begin
    (set! p.x 1)
    p.y))

(define (note [k : i64]) : i64
  (set! seen (+ seen k))
  seen)

(define (c1
  [a0 : i64]
  [a1 : Pair]
  [a2 : i64]
  [a3 : Pair]
  [a4 : Pair]
  [a5 : i64]
  [a6 : Pair]
  [a7 : i64]
  [a8 : i64]
  [a9 : i64]
  [a10 : i64]
  [a11 : i64]
  [_a12 : i64]
  [a13 : Pair]
  [_a14 : Pair]
  [_a15 : i64]) : i64
  (+
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+
                      (+
                        (+
                          (+
                            (+
                              (+
                                (+ (+ (+ 0 (* 3 a0)) (* 5 a1.x)) (* 7 a1.y))
                                (* 9 a2))
                              (* 11 a3.x))
                            (* 13 a3.y))
                          (* 15 a4.x))
                        (* 17 a4.y))
                      (* 19 a5))
                    (* 21 a6.x))
                  (* 23 a6.y))
                (* 25 a7))
              (* 27 a8))
            (* 29 a9))
          (* 31 a10))
        (* 33 a11))
      (* 37 a13.x))
    (* 39 a13.y)))

(define (f1
  [p0 : i64]
  [_p1 : i64]
  [p2 : Pair]
  [p3 : Pair]
  [_p4 : i64]
  [p5 : i64]
  [p6 : i64]
  [p7 : Pair]
  [p8 : i64]
  [p9 : i64])
  (:cold) : i64
  (let
    [v0 : i64 (- p7.x p7.y)]
    [v1 : i64
      (c1
        p9
        p7
        p3.y
        (Pair p7.x p6)
        (Pair p8 96)
        v0
        (Pair p5 p0)
        p0
        p2.y
        p5
        p0
        p7.y
        v0
        (Pair p7.x p5)
        p7
        p7.x)]
    [v2 : Pair (Pair v0 p6)]
    [_v5 : i64 (tch (&mut p2) 1)]
    [v6 : i64 1]
    [_v7 : i64 (tch (&mut p7) 9)]
    [v9 : i64 v2.x]
    [v10 : Pair (Pair v6 p5)]
    (begin
      (note p7.y)
      (note v1)
      (note v9)
      (note v10.y)
      p0)))

(define (run1) : i64
  (f1 407 350 (Pair 314 7) (Pair 103 179) 206 123 26 (Pair 231 268) 420 479))

(define (main) : i64
  (begin
    (run1)
    (if (= seen 77222)
      42
      1)))