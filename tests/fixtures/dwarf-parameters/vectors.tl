;; Vector functions a debugger stops in: at -O0 the formals have homes beside
;; the vector slots, and both keep their values.
(import stdlib.io)
(import stdlib.iterator)

(define (report [x : i64] [y : i64]) : i64
  (- x y))

;; More vectors at once than there are registers.
(define (blend
  [a : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [n : i64]
  [gain : i64]
  [_ratio : f64]
  [bias : i64]) : i64
  (foreach
    ([i : i64 0 n])
    (let
      [x : i64 (array-ref a i)]
      [v0 : i64
        (if (= (bit-and x 1) 0)
          (+ x 0)
          gain)]
      [v1 : i64
        (if (= (bit-and x 2) 0)
          (+ x 1)
          gain)]
      [v2 : i64
        (if (= (bit-and x 4) 0)
          (+ x 2)
          gain)]
      [v3 : i64
        (if (= (bit-and x 8) 0)
          (+ x 3)
          gain)]
      [v4 : i64
        (if (= (bit-and x 16) 0)
          (+ x 4)
          gain)]
      [v5 : i64
        (if (= (bit-and x 32) 0)
          (+ x 5)
          gain)]
      [v6 : i64
        (if (= (bit-and x 64) 0)
          (+ x 6)
          gain)]
      [v7 : i64
        (if (= (bit-and x 128) 0)
          (+ x 7)
          gain)]
      [v8 : i64
        (if (= (bit-and x 256) 0)
          (+ x 8)
          gain)]
      [v9 : i64
        (if (= (bit-and x 512) 0)
          (+ x 9)
          gain)]
      [v10 : i64
        (if (= (bit-and x 1024) 0)
          (+ x 10)
          gain)]
      [v11 : i64
        (if (= (bit-and x 2048) 0)
          (+ x 11)
          gain)]
      [v12 : i64
        (if (= (bit-and x 4096) 0)
          (+ x 12)
          gain)]
      [v13 : i64
        (if (= (bit-and x 8192) 0)
          (+ x 13)
          gain)]
      (set!
        (array-ref out i)
        (+
          (+
            (+
              (+
                (+
                  (+ (+ (+ (+ (+ (+ (+ (+ v0 v1) v2) v3) v4) v5) v6) v7) v8)
                  v9)
                v10)
              v11)
            v12)
          v13))))
  (+ (report (array-ref out 0) bias) bias))

(define (main) : i64
  (let
    [a : (Array i64 24) (make-array i64 24)]
    [out : (Array i64 24) (make-array i64 24)]
    [n : i64 (+ 20 (io.arg-count))]
    (for [i (iterator.range 0 24)]
      (set! (array-ref a i) i))
    (blend (& a) (&mut out) n 3 2.5 71)
    0))