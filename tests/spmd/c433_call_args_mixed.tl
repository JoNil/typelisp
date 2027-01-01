;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Nine uniform floats and nine uniform integers share a call with varying floats
;; and integers (#12513). `o` hands its arguments to `g` in another order. `main`
;; holds the expected values.
(define (g
  [u0 : f64]
  [u1 : i64]
  [u2 : f64]
  [u3 : i64]
  [u4 : f64]
  [u5 : i64]
  [u6 : f64]
  [u7 : i64]
  [u8 : f64]
  [u9 : i64]
  [u10 : f64]
  [u11 : i64]
  [u12 : f64]
  [u13 : i64]
  [u14 : f64]
  [u15 : i64]
  [u16 : f64]
  [u17 : i64]
  [v0 : f64]
  [v1 : i64]
  [v2 : f64]
  [v3 : i64]) : f64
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
                                (+
                                  (+
                                    (+
                                      (+
                                        (+
                                          (+
                                            (+ v0 (* u0 v0))
                                            (if (< u1 (cast 6 : i64))
                                              (cast 22 : f64)
                                              (cast 11 : f64)))
                                          (* u2 v0))
                                        (if (< u3 (cast 12 : i64))
                                          (cast 44 : f64)
                                          (cast 21 : f64)))
                                      (* u4 v0))
                                    (if (< u5 (cast 40 : i64))
                                      (cast 66 : f64)
                                      (cast 31 : f64)))
                                  (* u6 v0))
                                (if (< u7 (cast 3 : i64))
                                  (cast 88 : f64)
                                  (cast 41 : f64)))
                              (* u8 v0))
                            (if (< u9 (cast 6 : i64))
                              (cast 110 : f64)
                              (cast 51 : f64)))
                          (* u10 v0))
                        (if (< u11 (cast 12 : i64))
                          (cast 132 : f64)
                          (cast 61 : f64)))
                      (* u12 v0))
                    (if (< u13 (cast 40 : i64))
                      (cast 154 : f64)
                      (cast 71 : f64)))
                  (* u14 v0))
                (if (< u15 (cast 3 : i64))
                  (cast 176 : f64)
                  (cast 81 : f64)))
              (* u16 v0))
            (if (< u17 (cast 6 : i64))
              (cast 198 : f64)
              (cast 91 : f64)))
          (* v0 (cast 119 : f64)))
        (if (< v1 (cast 12 : i64))
          (cast 220 : f64)
          (cast 101 : f64)))
      (* v2 (cast 121 : f64)))
    (if (< v3 (cast 40 : i64))
      (cast 242 : f64)
      (cast 111 : f64))))

(define (o
  [u0 : f64]
  [u1 : i64]
  [u2 : f64]
  [u3 : i64]
  [u4 : f64]
  [u5 : i64]
  [u6 : f64]
  [u7 : i64]
  [u8 : f64]
  [u9 : i64]
  [u10 : f64]
  [u11 : i64]
  [u12 : f64]
  [u13 : i64]
  [u14 : f64]
  [u15 : i64]
  [u16 : f64]
  [u17 : i64]
  [v0 : f64]
  [v1 : i64]
  [v2 : f64]
  [v3 : i64]) : f64
  (+
    (g
      u16
      u17
      u14
      u15
      u12
      u13
      u10
      u11
      u8
      u9
      u6
      u7
      u4
      u5
      u2
      u3
      u0
      u1
      v2
      v3
      v0
      v1)
    (cast 1 : f64)))

(define (r
  [z : (&mut (Slice f64))]
  [x0f64 : (& (Slice f64))]
  [x1i64 : (& (Slice i64))]
  [x2f64 : (& (Slice f64))]
  [x3i64 : (& (Slice i64))]
  [u0 : f64]
  [u1 : i64]
  [u2 : f64]
  [u3 : i64]
  [u4 : f64]
  [u5 : i64]
  [u6 : f64]
  [u7 : i64]
  [u8 : f64]
  [u9 : i64]
  [u10 : f64]
  [u11 : i64]
  [u12 : f64]
  [u13 : i64]
  [u14 : f64]
  [u15 : i64]
  [u16 : f64]
  [u17 : i64]
  [n : i64]) : unit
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
      (set!
        (array-ref z i)
        (o
          u0
          u1
          u2
          u3
          u4
          u5
          u6
          u7
          u8
          u9
          u10
          u11
          u12
          u13
          u14
          u15
          u16
          u17
          (array-ref x0f64 i)
          (array-ref x1i64 i)
          (array-ref x2f64 i)
          (array-ref x3i64 i))))))

(define (main) : i64
  (let
    [z (make-array f64 40)]
    [x0f64 (make-array f64 40)]
    [x1i64 (make-array i64 40)]
    [x2f64 (make-array f64 40)]
    [x3i64 (make-array i64 40)]
    [e (make-array i64 40)]
    [k : i64 0]
    (while (< k 40)
      (set! (array-ref x0f64 k) (cast (+ 1 (* 1 k)) : f64))
      (set! (array-ref x1i64 k) (cast (+ 2 (* 3 k)) : i64))
      (set! (array-ref x2f64 k) (cast (+ 3 (* 5 k)) : f64))
      (set! (array-ref x3i64 k) (cast (+ 4 (* 7 k)) : i64))
      (set! k (+ k 1)))
    (set! (array-ref e 0) 2141)
    (set! (array-ref e 1) 3757)
    (set! (array-ref e 2) 5254)
    (set! (array-ref e 3) 6870)
    (set! (array-ref e 4) 8486)
    (set! (array-ref e 5) 10102)
    (set! (array-ref e 6) 11718)
    (set! (array-ref e 7) 13334)
    (set! (array-ref e 8) 14950)
    (set! (array-ref e 9) 16566)
    (set! (array-ref e 10) 18182)
    (set! (array-ref e 11) 19798)
    (set! (array-ref e 12) 21414)
    (set! (array-ref e 13) 22899)
    (set! (array-ref e 14) 24515)
    (set! (array-ref e 15) 26131)
    (set! (array-ref e 16) 27747)
    (set! (array-ref e 17) 29363)
    (set! (array-ref e 18) 30979)
    (set! (array-ref e 19) 32595)
    (set! (array-ref e 20) 34211)
    (set! (array-ref e 21) 35827)
    (set! (array-ref e 22) 37443)
    (set! (array-ref e 23) 39059)
    (set! (array-ref e 24) 40675)
    (set! (array-ref e 25) 42291)
    (set! (array-ref e 26) 43907)
    (set! (array-ref e 27) 45523)
    (set! (array-ref e 28) 47139)
    (r
      (&mut z)
      (& x0f64)
      (& x1i64)
      (& x2f64)
      (& x3i64)
      (cast 2 : f64)
      (cast 3 : i64)
      (cast 5 : f64)
      (cast 7 : i64)
      (cast 11 : f64)
      (cast 13 : i64)
      (cast 17 : f64)
      (cast 19 : i64)
      (cast 23 : f64)
      (cast 29 : i64)
      (cast 31 : f64)
      (cast 37 : i64)
      (cast 41 : f64)
      (cast 43 : i64)
      (cast 47 : f64)
      (cast 53 : i64)
      (cast 2 : f64)
      (cast 3 : i64)
      29)
    (set! k 0)
    (while (< k 40)
      (when (!= (cast (array-ref z k) : i64) (array-ref e k)) (return (+ k 1)))
      (set! k (+ k 1)))
    42))