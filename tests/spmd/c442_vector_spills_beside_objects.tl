;; C442: a loop with more vectors and lane masks live than registers, in a
;; function that also holds five frame objects: the arrays the loop reads and
;; writes, a pair and a short array. Calls fill and read them through their
;; addresses, so a vector slot that overlaps an object changes the lanes or the
;; sum. `ref` is the scalar result.
(defstruct Pair
  (x i64)
  (y i64))

;; The recursive helpers stay calls.
(define (put! [w : (&mut (Slice i64))] [v : i64] [k : i64]) : unit
  (when
    (< k (array-length w))
    (set! (array-ref w k) (+ v (* k k)))
    (put! w v (+ k 1))))

(define (sum [w : (& (Slice i64))] [k : i64]) : i64
  (if (>= k (array-length w))
    0
    (+ (* (+ k 1) (array-ref w k)) (sum w (+ k 1)))))

(define (copy! [to : (&mut (Slice i64))] [from : (& (Slice i64))] [k : i64]) : unit
  (when
    (< k (array-length to))
    (set! (array-ref to k) (array-ref from k))
    (copy! to from (+ k 1))))

(define (set-pair! [p : (&mut Pair)] [v : i64] [n : i64]) : unit
  (if (<= n 0)
    (begin
      (set! p.x v)
      (set! p.y (+ v 9)))
    (set-pair! p v (- n 1))))

(define (sum-pair [p : (& Pair)] [n : i64]) : i64
  (if (<= n 0)
    (+ (* 3 p.x) (* 5 p.y))
    (sum-pair p (- n 1))))

(define (fill [out : (&mut (Slice i64))] [n : i64]) : i64
  (let
    [a (make-array i64 29)]
    [mid : Pair (Pair 0 0)]
    [b (make-array i64 29)]
    [high (make-array i64 5)]
    [o (make-array i64 29)]
    (put! (&mut a) 100 0)
    (set-pair! (&mut mid) 200 2)
    (put! (&mut b) 300 0)
    (put! (&mut high) 500 0)
    (let
      [l : i64 (array-ref high 2)]
      [q : i64 mid.y]
      [h : i64 (array-ref high 4)]
      (foreach
        ([i : i64 0 n])
        (let
          [x : i64 (array-ref a i)]
          [y : i64 (array-ref b i)]
          [m0 : bool (= (bit-and x 1) 0)]
          [m1 : bool (= (bit-and x 2) 0)]
          [m2 : bool (= (bit-and x 4) 0)]
          [m3 : bool (= (bit-and x 8) 0)]
          [m4 : bool (= (bit-and x 16) 0)]
          [m5 : bool (= (bit-and x 32) 0)]
          [m6 : bool (= (bit-and x 64) 0)]
          [m7 : bool (= (bit-and x 128) 0)]
          [v0 : i64 (+ y (* x 3))]
          [v1 : i64 (+ y (* x 4))]
          [v2 : i64 (+ y (* x 5))]
          [v3 : i64 (+ y (* x 6))]
          [v4 : i64 (+ y (* x 7))]
          [v5 : i64 (+ y (* x 8))]
          [v6 : i64 (+ y (* x 9))]
          [v7 : i64 (+ y (* x 10))]
          [e0 : i64
            (if m0
              (+ x l)
              (- x v0))]
          [e1 : i64
            (if m1
              (+ e0 q)
              (- e0 v1))]
          [e2 : i64
            (if m2
              (+ e1 h)
              (- e1 v2))]
          [e3 : i64
            (if m3
              (+ e2 l)
              (- e2 v3))]
          [e4 : i64
            (if m4
              (+ e3 q)
              (- e3 v4))]
          [e5 : i64
            (if m5
              (+ e4 h)
              (- e4 v5))]
          [e6 : i64
            (if m6
              (+ e5 l)
              (- e5 v6))]
          [e7 : i64
            (if m7
              (+ e6 q)
              (- e6 v7))]
          [e8 : i64
            (if m7
              (- e7 v0)
              (+ e7 v7))]
          [e9 : i64
            (if m6
              (- e8 v1)
              (+ e8 v6))]
          [e10 : i64
            (if m5
              (- e9 v2)
              (+ e9 v5))]
          [e11 : i64
            (if m4
              (- e10 v3)
              (+ e10 v4))]
          [e12 : i64
            (if m3
              (- e11 v4)
              (+ e11 v3))]
          [e13 : i64
            (if m2
              (- e12 v5)
              (+ e12 v2))]
          [e14 : i64
            (if m1
              (- e13 v6)
              (+ e13 v1))]
          [e15 : i64
            (if m0
              (- e14 v7)
              (+ e14 v0))]
          (set! (array-ref o i) (+ e15 v0)))))
    (copy! out (& o) 0)
    (+
      (+ (sum (& a) 0) (sum (& b) 0))
      (+ (sum-pair (& mid) 2) (sum (& high) 0)))))

(define (ref [i : i64]) : i64
  (let
    [x : i64 (+ 100 (* i i))]
    [y : i64 (+ 300 (* i i))]
    [m0 : bool (= (bit-and x 1) 0)]
    [m1 : bool (= (bit-and x 2) 0)]
    [m2 : bool (= (bit-and x 4) 0)]
    [m3 : bool (= (bit-and x 8) 0)]
    [m4 : bool (= (bit-and x 16) 0)]
    [m5 : bool (= (bit-and x 32) 0)]
    [m6 : bool (= (bit-and x 64) 0)]
    [m7 : bool (= (bit-and x 128) 0)]
    [v0 : i64 (+ y (* x 3))]
    [v1 : i64 (+ y (* x 4))]
    [v2 : i64 (+ y (* x 5))]
    [v3 : i64 (+ y (* x 6))]
    [v4 : i64 (+ y (* x 7))]
    [v5 : i64 (+ y (* x 8))]
    [v6 : i64 (+ y (* x 9))]
    [v7 : i64 (+ y (* x 10))]
    [e0 : i64
      (if m0
        (+ x 504)
        (- x v0))]
    [e1 : i64
      (if m1
        (+ e0 209)
        (- e0 v1))]
    [e2 : i64
      (if m2
        (+ e1 516)
        (- e1 v2))]
    [e3 : i64
      (if m3
        (+ e2 504)
        (- e2 v3))]
    [e4 : i64
      (if m4
        (+ e3 209)
        (- e3 v4))]
    [e5 : i64
      (if m5
        (+ e4 516)
        (- e4 v5))]
    [e6 : i64
      (if m6
        (+ e5 504)
        (- e5 v6))]
    [e7 : i64
      (if m7
        (+ e6 209)
        (- e6 v7))]
    [e8 : i64
      (if m7
        (- e7 v0)
        (+ e7 v7))]
    [e9 : i64
      (if m6
        (- e8 v1)
        (+ e8 v6))]
    [e10 : i64
      (if m5
        (- e9 v2)
        (+ e9 v5))]
    [e11 : i64
      (if m4
        (- e10 v3)
        (+ e10 v4))]
    [e12 : i64
      (if m3
        (- e11 v4)
        (+ e11 v3))]
    [e13 : i64
      (if m2
        (- e12 v5)
        (+ e12 v2))]
    [e14 : i64
      (if m1
        (- e13 v6)
        (+ e13 v1))]
    [e15 : i64
      (if m0
        (- e14 v7)
        (+ e14 v0))]
    (+ e15 v0)))

(define (main) : i64
  (let
    [o (make-array i64 29)]
    [j : i64 0]
    (unless (= (fill (&mut o) 27) 528375) (return 1))
    (while (< j 29)
      (unless
        (=
          (array-ref o j)
          (if (< j 27)
            (ref j)
            0))
        (return 2))
      (set! j (+ j 1)))
    42))