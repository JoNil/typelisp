;; #12429: sums over more array bases than there are registers. A pair of loads
;; folded into two memory-operand adds reloaded the first array's spilled base
;; into the register holding the second array's base, and read the first array
;; twice. The loops pair the arrays differently and in both orders, so that the
;; borrowed register's array comes second in some pair. Every array has its own
;; weight, so a repeated or lost read changes the sum. Exits 42 when every
;; element matches.
(import stdlib.iterator)

(define (fill [xs : (&mut (Array i64 16))] [weight : i64]) : unit
  (for [i (iterator.range 0 16)]
    (set! (array-ref xs i) (* weight (+ i 1)))))

(define (sum-arrays
  [d0 : (&mut (Array i64 16))]
  [d1 : (&mut (Array i64 16))]
  [d2 : (&mut (Array i64 16))]
  [d3 : (&mut (Array i64 16))]
  [a0 : (& (Array i64 16))]
  [a1 : (& (Array i64 16))]
  [a2 : (& (Array i64 16))]
  [a3 : (& (Array i64 16))]
  [a4 : (& (Array i64 16))]
  [a5 : (& (Array i64 16))]
  [a6 : (& (Array i64 16))]
  [a7 : (& (Array i64 16))]
  [a8 : (& (Array i64 16))]
  [a9 : (& (Array i64 16))]
  [a10 : (& (Array i64 16))]
  [a11 : (& (Array i64 16))]
  [a12 : (& (Array i64 16))]
  [a13 : (& (Array i64 16))]
  [a14 : (& (Array i64 16))]
  [a15 : (& (Array i64 16))]
  [a16 : (& (Array i64 16))]
  [a17 : (& (Array i64 16))]
  [a18 : (& (Array i64 16))]
  [a19 : (& (Array i64 16))]
  [a20 : (& (Array i64 16))]
  [a21 : (& (Array i64 16))]
  [a22 : (& (Array i64 16))]
  [a23 : (& (Array i64 16))]
  [a24 : (& (Array i64 16))]
  [a25 : (& (Array i64 16))]
  [a26 : (& (Array i64 16))]
  [a27 : (& (Array i64 16))]
  [a28 : (& (Array i64 16))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref d0 i)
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
                                  (array-ref a0 i)
                                  (+ (array-ref a1 i) (array-ref a2 i)))
                                (+ (array-ref a3 i) (array-ref a4 i)))
                              (+ (array-ref a5 i) (array-ref a6 i)))
                            (+ (array-ref a7 i) (array-ref a8 i)))
                          (+ (array-ref a9 i) (array-ref a10 i)))
                        (+ (array-ref a11 i) (array-ref a12 i)))
                      (+ (array-ref a13 i) (array-ref a14 i)))
                    (+ (array-ref a15 i) (array-ref a16 i)))
                  (+ (array-ref a17 i) (array-ref a18 i)))
                (+ (array-ref a19 i) (array-ref a20 i)))
              (+ (array-ref a21 i) (array-ref a22 i)))
            (+ (array-ref a23 i) (array-ref a24 i)))
          (+ (array-ref a25 i) (array-ref a26 i)))
        (+ (array-ref a27 i) (array-ref a28 i)))))
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref d1 i)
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
                                  (array-ref a0 i)
                                  (+ (array-ref a2 i) (array-ref a1 i)))
                                (+ (array-ref a4 i) (array-ref a3 i)))
                              (+ (array-ref a6 i) (array-ref a5 i)))
                            (+ (array-ref a8 i) (array-ref a7 i)))
                          (+ (array-ref a10 i) (array-ref a9 i)))
                        (+ (array-ref a12 i) (array-ref a11 i)))
                      (+ (array-ref a14 i) (array-ref a13 i)))
                    (+ (array-ref a16 i) (array-ref a15 i)))
                  (+ (array-ref a18 i) (array-ref a17 i)))
                (+ (array-ref a20 i) (array-ref a19 i)))
              (+ (array-ref a22 i) (array-ref a21 i)))
            (+ (array-ref a24 i) (array-ref a23 i)))
          (+ (array-ref a26 i) (array-ref a25 i)))
        (+ (array-ref a28 i) (array-ref a27 i)))))
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref d2 i)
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
                                  (array-ref a1 i)
                                  (+ (array-ref a2 i) (array-ref a3 i)))
                                (+ (array-ref a4 i) (array-ref a5 i)))
                              (+ (array-ref a6 i) (array-ref a7 i)))
                            (+ (array-ref a8 i) (array-ref a9 i)))
                          (+ (array-ref a10 i) (array-ref a11 i)))
                        (+ (array-ref a12 i) (array-ref a13 i)))
                      (+ (array-ref a14 i) (array-ref a15 i)))
                    (+ (array-ref a16 i) (array-ref a17 i)))
                  (+ (array-ref a18 i) (array-ref a19 i)))
                (+ (array-ref a20 i) (array-ref a21 i)))
              (+ (array-ref a22 i) (array-ref a23 i)))
            (+ (array-ref a24 i) (array-ref a25 i)))
          (+ (array-ref a26 i) (array-ref a27 i)))
        (+ (array-ref a28 i) (array-ref a0 i)))))
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref d3 i)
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
                                  (array-ref a1 i)
                                  (+ (array-ref a3 i) (array-ref a2 i)))
                                (+ (array-ref a5 i) (array-ref a4 i)))
                              (+ (array-ref a7 i) (array-ref a6 i)))
                            (+ (array-ref a9 i) (array-ref a8 i)))
                          (+ (array-ref a11 i) (array-ref a10 i)))
                        (+ (array-ref a13 i) (array-ref a12 i)))
                      (+ (array-ref a15 i) (array-ref a14 i)))
                    (+ (array-ref a17 i) (array-ref a16 i)))
                  (+ (array-ref a19 i) (array-ref a18 i)))
                (+ (array-ref a21 i) (array-ref a20 i)))
              (+ (array-ref a23 i) (array-ref a22 i)))
            (+ (array-ref a25 i) (array-ref a24 i)))
          (+ (array-ref a27 i) (array-ref a26 i)))
        (+ (array-ref a0 i) (array-ref a28 i))))))

(define (main) : i64
  (let
    [d0 (make-array i64 16)]
    [d1 (make-array i64 16)]
    [d2 (make-array i64 16)]
    [d3 (make-array i64 16)]
    [a0 (make-array i64 16)]
    [a1 (make-array i64 16)]
    [a2 (make-array i64 16)]
    [a3 (make-array i64 16)]
    [a4 (make-array i64 16)]
    [a5 (make-array i64 16)]
    [a6 (make-array i64 16)]
    [a7 (make-array i64 16)]
    [a8 (make-array i64 16)]
    [a9 (make-array i64 16)]
    [a10 (make-array i64 16)]
    [a11 (make-array i64 16)]
    [a12 (make-array i64 16)]
    [a13 (make-array i64 16)]
    [a14 (make-array i64 16)]
    [a15 (make-array i64 16)]
    [a16 (make-array i64 16)]
    [a17 (make-array i64 16)]
    [a18 (make-array i64 16)]
    [a19 (make-array i64 16)]
    [a20 (make-array i64 16)]
    [a21 (make-array i64 16)]
    [a22 (make-array i64 16)]
    [a23 (make-array i64 16)]
    [a24 (make-array i64 16)]
    [a25 (make-array i64 16)]
    [a26 (make-array i64 16)]
    [a27 (make-array i64 16)]
    [a28 (make-array i64 16)]
    (fill (&mut a0) 1)
    (fill (&mut a1) 2)
    (fill (&mut a2) 4)
    (fill (&mut a3) 8)
    (fill (&mut a4) 16)
    (fill (&mut a5) 32)
    (fill (&mut a6) 64)
    (fill (&mut a7) 128)
    (fill (&mut a8) 256)
    (fill (&mut a9) 512)
    (fill (&mut a10) 1024)
    (fill (&mut a11) 2048)
    (fill (&mut a12) 4096)
    (fill (&mut a13) 8192)
    (fill (&mut a14) 16384)
    (fill (&mut a15) 32768)
    (fill (&mut a16) 65536)
    (fill (&mut a17) 131072)
    (fill (&mut a18) 262144)
    (fill (&mut a19) 524288)
    (fill (&mut a20) 1048576)
    (fill (&mut a21) 2097152)
    (fill (&mut a22) 4194304)
    (fill (&mut a23) 8388608)
    (fill (&mut a24) 16777216)
    (fill (&mut a25) 33554432)
    (fill (&mut a26) 67108864)
    (fill (&mut a27) 134217728)
    (fill (&mut a28) 268435456)
    (sum-arrays
      (&mut d0)
      (&mut d1)
      (&mut d2)
      (&mut d3)
      (& a0)
      (& a1)
      (& a2)
      (& a3)
      (& a4)
      (& a5)
      (& a6)
      (& a7)
      (& a8)
      (& a9)
      (& a10)
      (& a11)
      (& a12)
      (& a13)
      (& a14)
      (& a15)
      (& a16)
      (& a17)
      (& a18)
      (& a19)
      (& a20)
      (& a21)
      (& a22)
      (& a23)
      (& a24)
      (& a25)
      (& a26)
      (& a27)
      (& a28)
      16)
    (for [i (iterator.range 0 16)]
      (when (!= (array-ref d0 i) (* 536870911 (+ i 1))) (return 1))
      (when (!= (array-ref d1 i) (* 536870911 (+ i 1))) (return 2))
      (when (!= (array-ref d2 i) (* 536870911 (+ i 1))) (return 3))
      (when (!= (array-ref d3 i) (* 536870911 (+ i 1))) (return 4)))
    42))