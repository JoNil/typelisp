;; C421: ten lane masks and eight vectors live at once, more than the opmask
;; and vector registers hold, so both are spilled. Each mask is read twice, in
;; opposite orders; `ref` is the scalar result.
(define (fill
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x : i64 (array-ref a i)]
      [m0 : bool (= (bit-and x 1) 0)]
      [m1 : bool (= (bit-and x 2) 0)]
      [m2 : bool (= (bit-and x 4) 0)]
      [m3 : bool (= (bit-and x 8) 0)]
      [m4 : bool (= (bit-and x 16) 0)]
      [m5 : bool (= (bit-and x 32) 0)]
      [m6 : bool (= (bit-and x 64) 0)]
      [m7 : bool (= (bit-and x 128) 0)]
      [m8 : bool (= (bit-and x 256) 0)]
      [m9 : bool (= (bit-and x 512) 0)]
      [v0 : i64 (+ (array-ref b i) (* x 3))]
      [v1 : i64 (+ (array-ref b i) (* x 4))]
      [v2 : i64 (+ (array-ref b i) (* x 5))]
      [v3 : i64 (+ (array-ref b i) (* x 6))]
      [v4 : i64 (+ (array-ref b i) (* x 7))]
      [v5 : i64 (+ (array-ref b i) (* x 8))]
      [v6 : i64 (+ (array-ref b i) (* x 9))]
      [v7 : i64 (+ (array-ref b i) (* x 10))]
      [e0 : i64
        (if m0
          (+ x 1)
          (- x 2))]
      [e1 : i64
        (if m1
          (+ e0 3)
          (- e0 3))]
      [e2 : i64
        (if m2
          (+ e1 9)
          (- e1 4))]
      [e3 : i64
        (if m3
          (+ e2 27)
          (- e2 5))]
      [e4 : i64
        (if m4
          (+ e3 81)
          (- e3 6))]
      [e5 : i64
        (if m5
          (+ e4 243)
          (- e4 7))]
      [e6 : i64
        (if m6
          (+ e5 729)
          (- e5 8))]
      [e7 : i64
        (if m7
          (+ e6 2187)
          (- e6 9))]
      [e8 : i64
        (if m8
          (+ e7 6561)
          (- e7 10))]
      [e9 : i64
        (if m9
          (+ e8 1)
          (- e8 11))]
      [e10 : i64
        (if m9
          (- e9 46)
          (+ e9 25))]
      [e11 : i64
        (if m8
          (- e10 41)
          (+ e10 23))]
      [e12 : i64
        (if m7
          (- e11 36)
          (+ e11 21))]
      [e13 : i64
        (if m6
          (- e12 31)
          (+ e12 19))]
      [e14 : i64
        (if m5
          (- e13 26)
          (+ e13 17))]
      [e15 : i64
        (if m4
          (- e14 21)
          (+ e14 15))]
      [e16 : i64
        (if m3
          (- e15 16)
          (+ e15 13))]
      [e17 : i64
        (if m2
          (- e16 11)
          (+ e16 11))]
      [e18 : i64
        (if m1
          (- e17 6)
          (+ e17 9))]
      [e19 : i64
        (if m0
          (- e18 1)
          (+ e18 7))]
      [e20 : i64
        (if m0
          (- e19 v7)
          (+ e19 v0))]
      [e21 : i64
        (if m1
          (- e20 v6)
          (+ e20 v1))]
      [e22 : i64
        (if m2
          (- e21 v5)
          (+ e21 v2))]
      [e23 : i64
        (if m3
          (- e22 v4)
          (+ e22 v3))]
      [e24 : i64
        (if m4
          (- e23 v3)
          (+ e23 v4))]
      [e25 : i64
        (if m5
          (- e24 v2)
          (+ e24 v5))]
      [e26 : i64
        (if m6
          (- e25 v1)
          (+ e25 v6))]
      [e27 : i64
        (if m7
          (- e26 v0)
          (+ e26 v7))]
      (set! (array-ref out i) e27))))

(define (ref
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64]) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (let
        [x : i64 (array-ref a i)]
        [m0 : bool (= (bit-and x 1) 0)]
        [m1 : bool (= (bit-and x 2) 0)]
        [m2 : bool (= (bit-and x 4) 0)]
        [m3 : bool (= (bit-and x 8) 0)]
        [m4 : bool (= (bit-and x 16) 0)]
        [m5 : bool (= (bit-and x 32) 0)]
        [m6 : bool (= (bit-and x 64) 0)]
        [m7 : bool (= (bit-and x 128) 0)]
        [m8 : bool (= (bit-and x 256) 0)]
        [m9 : bool (= (bit-and x 512) 0)]
        [v0 : i64 (+ (array-ref b i) (* x 3))]
        [v1 : i64 (+ (array-ref b i) (* x 4))]
        [v2 : i64 (+ (array-ref b i) (* x 5))]
        [v3 : i64 (+ (array-ref b i) (* x 6))]
        [v4 : i64 (+ (array-ref b i) (* x 7))]
        [v5 : i64 (+ (array-ref b i) (* x 8))]
        [v6 : i64 (+ (array-ref b i) (* x 9))]
        [v7 : i64 (+ (array-ref b i) (* x 10))]
        [e0 : i64
          (if m0
            (+ x 1)
            (- x 2))]
        [e1 : i64
          (if m1
            (+ e0 3)
            (- e0 3))]
        [e2 : i64
          (if m2
            (+ e1 9)
            (- e1 4))]
        [e3 : i64
          (if m3
            (+ e2 27)
            (- e2 5))]
        [e4 : i64
          (if m4
            (+ e3 81)
            (- e3 6))]
        [e5 : i64
          (if m5
            (+ e4 243)
            (- e4 7))]
        [e6 : i64
          (if m6
            (+ e5 729)
            (- e5 8))]
        [e7 : i64
          (if m7
            (+ e6 2187)
            (- e6 9))]
        [e8 : i64
          (if m8
            (+ e7 6561)
            (- e7 10))]
        [e9 : i64
          (if m9
            (+ e8 1)
            (- e8 11))]
        [e10 : i64
          (if m9
            (- e9 46)
            (+ e9 25))]
        [e11 : i64
          (if m8
            (- e10 41)
            (+ e10 23))]
        [e12 : i64
          (if m7
            (- e11 36)
            (+ e11 21))]
        [e13 : i64
          (if m6
            (- e12 31)
            (+ e12 19))]
        [e14 : i64
          (if m5
            (- e13 26)
            (+ e13 17))]
        [e15 : i64
          (if m4
            (- e14 21)
            (+ e14 15))]
        [e16 : i64
          (if m3
            (- e15 16)
            (+ e15 13))]
        [e17 : i64
          (if m2
            (- e16 11)
            (+ e16 11))]
        [e18 : i64
          (if m1
            (- e17 6)
            (+ e17 9))]
        [e19 : i64
          (if m0
            (- e18 1)
            (+ e18 7))]
        [e20 : i64
          (if m0
            (- e19 v7)
            (+ e19 v0))]
        [e21 : i64
          (if m1
            (- e20 v6)
            (+ e20 v1))]
        [e22 : i64
          (if m2
            (- e21 v5)
            (+ e21 v2))]
        [e23 : i64
          (if m3
            (- e22 v4)
            (+ e22 v3))]
        [e24 : i64
          (if m4
            (- e23 v3)
            (+ e23 v4))]
        [e25 : i64
          (if m5
            (- e24 v2)
            (+ e24 v5))]
        [e26 : i64
          (if m6
            (- e25 v1)
            (+ e25 v6))]
        [e27 : i64
          (if m7
            (- e26 v0)
            (+ e26 v7))]
        (set! (array-ref out i) e27))
      (set! i (+ i 1)))))

(define (main) : i64
  (let
    [a (make-array i64 29)]
    [b (make-array i64 29)]
    [o (make-array i64 29)]
    [p (make-array i64 29)]
    [j : i64 0]
    [ok : bool true]
    (while (< j 29)
      (set! (array-ref a j) (% (* (+ j 7) 7919) 65521))
      (set! (array-ref b j) (* j 31))
      (set! j (+ j 1)))
    (fill (&mut o) (& a) (& b) 27)
    (ref (&mut p) (& a) (& b) 27)
    (set! j 0)
    (while (< j 29)
      (unless (= (array-ref o j) (array-ref p j)) (set! ok false))
      (set! j (+ j 1)))
    (if ok
      42
      1)))