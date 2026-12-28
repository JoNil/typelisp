;; Loop variables trade places on two edges into one join: rotations, swaps and
;; constants, more of them than registers. So an edge copy needs a scratch for a
;; slot, a wide constant or a cycle, and must not take a register that the same
;; edge has just filled. `reference` does the same moves from a table, in memory:
;; an entry is the place a value comes from, or a constant when negative.
(import stdlib.io)
(import stdlib.iterator)

(define (reference
  [v : (&mut (Array i64 24))]
  [count : i64]
  [n : i64]
  [even : (& (Array i64 24))]
  [odd : (& (Array i64 24))])
  (:cold) : i64
  (let
    [k : i64 n]
    [r : i64 0]
    (while (> k 0)
      (let
        [old : (Array i64 24) (make-array i64 24)]
        (for [i (iterator.range 0 count)]
          (set! (array-ref old i) (array-ref v i)))
        (for [i (iterator.range 0 count)]
          (let
            [m : i64
              (if (= (bit-and k 1) 0)
                (array-ref even i)
                (array-ref odd i))]
            (set!
              (array-ref v i)
              (if (< m 0)
                (- 0 m)
                (array-ref old m))))))
      (set! k (- k 1)))
    (for [i (iterator.range 0 count)]
      (set! r (bit-and (+ (* r 7) (array-ref v i)) 0xffffffff)))
    r))

(define (moves-0 [p : (& (Array i64 24))] [n : i64])
  (:cold) : i64
  (let
    [v0 : i64 (array-ref p 0)]
    [v1 : i64 (array-ref p 1)]
    [v2 : i64 (array-ref p 2)]
    [v3 : i64 (array-ref p 3)]
    [v4 : i64 (array-ref p 4)]
    [v5 : i64 (array-ref p 5)]
    [v6 : i64 (array-ref p 6)]
    [v7 : i64 (array-ref p 7)]
    [v8 : i64 (array-ref p 8)]
    [v9 : i64 (array-ref p 9)]
    [v10 : i64 (array-ref p 10)]
    [v11 : i64 (array-ref p 11)]
    [v12 : i64 (array-ref p 12)]
    [v13 : i64 (array-ref p 13)]
    [k : i64 n]
    [r : i64 0]
    (while (> k 0)
      (if (= (bit-and k 1) 0)
        (let
          [t0 : i64 v0]
          [t1 : i64 v1]
          [t2 : i64 v2]
          [t3 : i64 v3]
          [t5 : i64 v5]
          [t6 : i64 v6]
          [t7 : i64 v7]
          [t9 : i64 v9]
          [t10 : i64 v10]
          [t11 : i64 v11]
          [t12 : i64 v12]
          [t13 : i64 v13]
          (set! v0 t1)
          (set! v1 t2)
          (set! v2 t3)
          (set! v3 223338299444)
          (set! v4 t5)
          (set! v5 t6)
          (set! v6 t7)
          (set! v7 422)
          (set! v8 t9)
          (set! v9 t10)
          (set! v10 t11)
          (set! v11 t12)
          (set! v12 t13)
          (set! v13 t0))
        (let
          [t1 : i64 v1]
          [t2 : i64 v2]
          [t3 : i64 v3]
          [t4 : i64 v4]
          [t5 : i64 v5]
          [t6 : i64 v6]
          [t7 : i64 v7]
          [t9 : i64 v9]
          [t10 : i64 v10]
          [t11 : i64 v11]
          [t12 : i64 v12]
          [t13 : i64 v13]
          (set! v0 t3)
          (set! v1 t9)
          (set! v2 t4)
          (set! v3 t5)
          (set! v4 t10)
          (set! v5 738)
          (set! v6 t13)
          (set! v7 t2)
          (set! v8 t1)
          (set! v9 68719476752)
          (set! v10 t7)
          (set! v11 t6)
          (set! v12 t11)
          (set! v13 t12)))
      (set! k (- k 1)))
    (set! r (bit-and (+ (* r 7) v0) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v1) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v2) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v3) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v4) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v5) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v6) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v7) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v8) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v9) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v10) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v11) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v12) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v13) 0xffffffff))
    r))

(define (moves-1 [p : (& (Array i64 24))] [n : i64])
  (:cold) : i64
  (let
    [v0 : i64 (array-ref p 0)]
    [v1 : i64 (array-ref p 1)]
    [v2 : i64 (array-ref p 2)]
    [v3 : i64 (array-ref p 3)]
    [v4 : i64 (array-ref p 4)]
    [v5 : i64 (array-ref p 5)]
    [v6 : i64 (array-ref p 6)]
    [v7 : i64 (array-ref p 7)]
    [v8 : i64 (array-ref p 8)]
    [v9 : i64 (array-ref p 9)]
    [v10 : i64 (array-ref p 10)]
    [v11 : i64 (array-ref p 11)]
    [v12 : i64 (array-ref p 12)]
    [v13 : i64 (array-ref p 13)]
    [v14 : i64 (array-ref p 14)]
    [v15 : i64 (array-ref p 15)]
    [v16 : i64 (array-ref p 16)]
    [k : i64 n]
    [r : i64 0]
    (while (> k 0)
      (if (= (bit-and k 1) 0)
        (let
          [t0 : i64 v0]
          [t1 : i64 v1]
          [t3 : i64 v3]
          [t6 : i64 v6]
          [t10 : i64 v10]
          [t11 : i64 v11]
          [t12 : i64 v12]
          [t13 : i64 v13]
          [t14 : i64 v14]
          [t15 : i64 v15]
          [t16 : i64 v16]
          (set! v0 t1)
          (set! v1 47244640267)
          (set! v2 t3)
          (set! v3 625)
          (set! v4 404)
          (set! v5 t6)
          (set! v6 287762808899)
          (set! v7 352187318354)
          (set! v8 369367187542)
          (set! v9 t10)
          (set! v10 t11)
          (set! v11 t12)
          (set! v12 t13)
          (set! v13 t14)
          (set! v14 t15)
          (set! v15 t16)
          (set! v16 t0))
        (let
          [t0 : i64 v0]
          [t2 : i64 v2]
          [t3 : i64 v3]
          [t4 : i64 v4]
          [t5 : i64 v5]
          [t6 : i64 v6]
          [t7 : i64 v7]
          [t8 : i64 v8]
          [t9 : i64 v9]
          [t10 : i64 v10]
          [t11 : i64 v11]
          [t12 : i64 v12]
          [t13 : i64 v13]
          [t14 : i64 v14]
          (set! v0 17179869188)
          (set! v1 t0)
          (set! v2 t3)
          (set! v3 t2)
          (set! v4 t5)
          (set! v5 t4)
          (set! v6 t7)
          (set! v7 t6)
          (set! v8 t9)
          (set! v9 t8)
          (set! v10 t11)
          (set! v11 t10)
          (set! v12 t13)
          (set! v13 t12)
          (set! v14 47244640267)
          (set! v15 t14)
          (set! v16 201863462959)))
      (set! k (- k 1)))
    (set! r (bit-and (+ (* r 7) v0) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v1) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v2) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v3) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v4) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v5) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v6) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v7) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v8) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v9) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v10) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v11) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v12) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v13) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v14) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v15) 0xffffffff))
    (set! r (bit-and (+ (* r 7) v16) 0xffffffff))
    r))

(define (moves-2 [p : (& (Array i64 24))] [n : i64])
  (:cold) : i64
  (let
    [v0 : f64 (cast (array-ref p 0) : f64)]
    [v1 : f64 (cast (array-ref p 1) : f64)]
    [v2 : f64 (cast (array-ref p 2) : f64)]
    [v3 : f64 (cast (array-ref p 3) : f64)]
    [v4 : f64 (cast (array-ref p 4) : f64)]
    [v5 : f64 (cast (array-ref p 5) : f64)]
    [v6 : f64 (cast (array-ref p 6) : f64)]
    [v7 : f64 (cast (array-ref p 7) : f64)]
    [v8 : f64 (cast (array-ref p 8) : f64)]
    [v9 : f64 (cast (array-ref p 9) : f64)]
    [v10 : f64 (cast (array-ref p 10) : f64)]
    [v11 : f64 (cast (array-ref p 11) : f64)]
    [v12 : f64 (cast (array-ref p 12) : f64)]
    [v13 : f64 (cast (array-ref p 13) : f64)]
    [v14 : f64 (cast (array-ref p 14) : f64)]
    [v15 : f64 (cast (array-ref p 15) : f64)]
    [v16 : f64 (cast (array-ref p 16) : f64)]
    [k : i64 n]
    [r : i64 0]
    (while (> k 0)
      (if (= (bit-and k 1) 0)
        (let
          [t0 : f64 v0]
          [t1 : f64 v1]
          [t2 : f64 v2]
          [t3 : f64 v3]
          [t4 : f64 v4]
          [t5 : f64 v5]
          [t6 : f64 v6]
          [t7 : f64 v7]
          [t8 : f64 v8]
          [t9 : f64 v9]
          [t10 : f64 v10]
          [t11 : f64 v11]
          [t12 : f64 v12]
          [t13 : f64 v13]
          [t14 : f64 v14]
          [t15 : f64 v15]
          (set! v0 t1)
          (set! v1 t0)
          (set! v2 t3)
          (set! v3 t2)
          (set! v4 t5)
          (set! v5 t4)
          (set! v6 t7)
          (set! v7 t6)
          (set! v8 t9)
          (set! v9 t8)
          (set! v10 t11)
          (set! v11 t10)
          (set! v12 t13)
          (set! v13 t12)
          (set! v14 t15)
          (set! v15 t14))
        (let
          [t0 : f64 v0]
          [t1 : f64 v1]
          [t2 : f64 v2]
          [t3 : f64 v3]
          [t4 : f64 v4]
          [t5 : f64 v5]
          [t6 : f64 v6]
          [t7 : f64 v7]
          [t8 : f64 v8]
          [t9 : f64 v9]
          [t10 : f64 v10]
          [t11 : f64 v11]
          [t12 : f64 v12]
          [t13 : f64 v13]
          [t14 : f64 v14]
          [t15 : f64 v15]
          [t16 : f64 v16]
          (set! v0 t5)
          (set! v1 t16)
          (set! v2 t15)
          (set! v3 t4)
          (set! v4 t12)
          (set! v5 t14)
          (set! v6 t2)
          (set! v7 t13)
          (set! v8 t11)
          (set! v9 t0)
          (set! v10 t3)
          (set! v11 t8)
          (set! v12 t9)
          (set! v13 t6)
          (set! v14 t10)
          (set! v15 t1)
          (set! v16 t7)))
      (set! k (- k 1)))
    (set! r (bit-and (+ (* r 7) (cast v0 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v1 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v2 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v3 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v4 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v5 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v6 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v7 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v8 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v9 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v10 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v11 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v12 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v13 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v14 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v15 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v16 : i64)) 0xffffffff))
    r))

(define (moves-3 [p : (& (Array i64 24))] [n : i64])
  (:cold) : i64
  (let
    [v0 : f32 (cast (array-ref p 0) : f32)]
    [v1 : f32 (cast (array-ref p 1) : f32)]
    [v2 : f32 (cast (array-ref p 2) : f32)]
    [v3 : f32 (cast (array-ref p 3) : f32)]
    [v4 : f32 (cast (array-ref p 4) : f32)]
    [v5 : f32 (cast (array-ref p 5) : f32)]
    [v6 : f32 (cast (array-ref p 6) : f32)]
    [v7 : f32 (cast (array-ref p 7) : f32)]
    [v8 : f32 (cast (array-ref p 8) : f32)]
    [v9 : f32 (cast (array-ref p 9) : f32)]
    [v10 : f32 (cast (array-ref p 10) : f32)]
    [v11 : f32 (cast (array-ref p 11) : f32)]
    [v12 : f32 (cast (array-ref p 12) : f32)]
    [v13 : f32 (cast (array-ref p 13) : f32)]
    [v14 : f32 (cast (array-ref p 14) : f32)]
    [v15 : f32 (cast (array-ref p 15) : f32)]
    [v16 : f32 (cast (array-ref p 16) : f32)]
    [v17 : f32 (cast (array-ref p 17) : f32)]
    [v18 : f32 (cast (array-ref p 18) : f32)]
    [k : i64 n]
    [r : i64 0]
    (while (> k 0)
      (if (= (bit-and k 1) 0)
        (let
          [t0 : f32 v0]
          [t1 : f32 v1]
          [t2 : f32 v2]
          [t3 : f32 v3]
          [t4 : f32 v4]
          [t5 : f32 v5]
          [t7 : f32 v7]
          [t8 : f32 v8]
          [t9 : f32 v9]
          [t10 : f32 v10]
          [t11 : f32 v11]
          [t12 : f32 v12]
          [t13 : f32 v13]
          [t14 : f32 v14]
          [t15 : f32 v15]
          [t16 : f32 v16]
          [t17 : f32 v17]
          [t18 : f32 v18]
          (set! v0 t9)
          (set! v1 t10)
          (set! v2 t12)
          (set! v3 t16)
          (set! v4 t18)
          (set! v5 t2)
          (set! v7 t14)
          (set! v8 t5)
          (set! v9 t17)
          (set! v10 t7)
          (set! v11 t8)
          (set! v12 t0)
          (set! v13 t3)
          (set! v14 t11)
          (set! v15 t1)
          (set! v16 t4)
          (set! v17 t13)
          (set! v18 t15))
        (let
          [t0 : f32 v0]
          [t1 : f32 v1]
          [t2 : f32 v2]
          [t3 : f32 v3]
          [t5 : f32 v5]
          [t6 : f32 v6]
          [t7 : f32 v7]
          [t8 : f32 v8]
          [t9 : f32 v9]
          [t10 : f32 v10]
          [t11 : f32 v11]
          [t12 : f32 v12]
          [t13 : f32 v13]
          [t14 : f32 v14]
          [t15 : f32 v15]
          [t16 : f32 v16]
          [t17 : f32 v17]
          [t18 : f32 v18]
          (set! v0 t5)
          (set! v1 t16)
          (set! v2 t17)
          (set! v3 t15)
          (set! v5 t14)
          (set! v6 t8)
          (set! v7 t3)
          (set! v8 t12)
          (set! v9 t10)
          (set! v10 t18)
          (set! v11 t9)
          (set! v12 t0)
          (set! v13 t2)
          (set! v14 t7)
          (set! v15 t13)
          (set! v16 t1)
          (set! v17 t11)
          (set! v18 t6)))
      (set! k (- k 1)))
    (set! r (bit-and (+ (* r 7) (cast v0 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v1 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v2 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v3 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v4 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v5 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v6 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v7 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v8 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v9 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v10 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v11 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v12 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v13 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v14 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v15 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v16 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v17 : i64)) 0xffffffff))
    (set! r (bit-and (+ (* r 7) (cast v18 : i64)) 0xffffffff))
    r))

(define (main) : i64
  (let
    [bad : i64 0]
    (for [n (iterator.range 0 9)]
      (let
        [p : (Array i64 24) (make-array i64 24)]
        (for [i (iterator.range 0 24)]
          (set! (array-ref p i) (+ (* i 37) 5)))
        (let
          [q : (Array i64 24) p]
          [even : (Array i64 24)
            (array
              1
              2
              3
              -223338299444
              5
              6
              7
              -422
              9
              10
              11
              12
              13
              0
              0
              0
              0
              0
              0
              0
              0
              0
              0
              0)]
          [odd : (Array i64 24)
            (array
              3
              9
              4
              5
              10
              -738
              13
              2
              1
              -68719476752
              7
              6
              11
              12
              0
              0
              0
              0
              0
              0
              0
              0
              0
              0)]
          (when
            (!= (moves-0 (& p) n) (reference (&mut q) 14 n (& even) (& odd)))
            (io.println "moves-0 differs after {} rounds" n)
            (set! bad (+ bad 1))))
        (let
          [q : (Array i64 24) p]
          [even : (Array i64 24)
            (array
              1
              -47244640267
              3
              -625
              -404
              6
              -287762808899
              -352187318354
              -369367187542
              10
              11
              12
              13
              14
              15
              16
              0
              0
              0
              0
              0
              0
              0
              0)]
          [odd : (Array i64 24)
            (array
              -17179869188
              0
              3
              2
              5
              4
              7
              6
              9
              8
              11
              10
              13
              12
              -47244640267
              14
              -201863462959
              0
              0
              0
              0
              0
              0
              0)]
          (when
            (!= (moves-1 (& p) n) (reference (&mut q) 17 n (& even) (& odd)))
            (io.println "moves-1 differs after {} rounds" n)
            (set! bad (+ bad 1))))
        (let
          [q : (Array i64 24) p]
          [even : (Array i64 24)
            (array 1 0 3 2 5 4 7 6 9 8 11 10 13 12 15 14 16 0 0 0 0 0 0 0)]
          [odd : (Array i64 24)
            (array 5 16 15 4 12 14 2 13 11 0 3 8 9 6 10 1 7 0 0 0 0 0 0 0)]
          (when
            (!= (moves-2 (& p) n) (reference (&mut q) 17 n (& even) (& odd)))
            (io.println "moves-2 differs after {} rounds" n)
            (set! bad (+ bad 1))))
        (let
          [q : (Array i64 24) p]
          [even : (Array i64 24)
            (array 9 10 12 16 18 2 6 14 5 17 7 8 0 3 11 1 4 13 15 0 0 0 0 0)]
          [odd : (Array i64 24)
            (array 5 16 17 15 4 14 8 3 12 10 18 9 0 2 7 13 1 11 6 0 0 0 0 0)]
          (when
            (!= (moves-3 (& p) n) (reference (&mut q) 19 n (& even) (& odd)))
            (io.println "moves-3 differs after {} rounds" n)
            (set! bad (+ bad 1))))))
    (io.println "{} differ" bad)
    bad))