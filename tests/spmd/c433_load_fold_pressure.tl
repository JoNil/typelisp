;; More vector loads than general registers for their base addresses (#12421):
;; a load whose folded form finds no scratch register is lowered again on its
;; own, and the op after it must then read the loaded register. Array `k`
;; holds only bit `k`, so a lost or doubled load changes the sum. Exits 42.
(define (sum14
  [n : i64]
  [a0 : (& (Slice i64))]
  [a1 : (& (Slice i64))]
  [a2 : (& (Slice i64))]
  [a3 : (& (Slice i64))]
  [a4 : (& (Slice i64))]
  [a5 : (& (Slice i64))]
  [a6 : (& (Slice i64))]
  [a7 : (& (Slice i64))]
  [a8 : (& (Slice i64))]
  [a9 : (& (Slice i64))]
  [a10 : (& (Slice i64))]
  [a11 : (& (Slice i64))]
  [a12 : (& (Slice i64))]
  [a13 : (& (Slice i64))]) : i64
  (spmd-reduce
    sum
    ([i : i64 0 n])
    0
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
                            (+ (array-ref a0 i) (array-ref a1 i))
                            (array-ref a2 i))
                          (array-ref a3 i))
                        (array-ref a4 i))
                      (array-ref a5 i))
                    (array-ref a6 i))
                  (array-ref a7 i))
                (array-ref a8 i))
              (array-ref a9 i))
            (array-ref a10 i))
          (array-ref a11 i))
        (array-ref a12 i))
      (array-ref a13 i))))

(define (add10
  [dst : (&mut (Array i64 19))]
  [n : i64]
  [a0 : (& (Array i64 19))]
  [a1 : (& (Array i64 19))]
  [a2 : (& (Array i64 19))]
  [a3 : (& (Array i64 19))]
  [a4 : (& (Array i64 19))]
  [a5 : (& (Array i64 19))]
  [a6 : (& (Array i64 19))]
  [a7 : (& (Array i64 19))]
  [a8 : (& (Array i64 19))]
  [a9 : (& (Array i64 19))]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+ (+ (array-ref a0 i) (array-ref a1 i)) (array-ref a2 i))
                    (array-ref a3 i))
                  (array-ref a4 i))
                (array-ref a5 i))
              (array-ref a6 i))
            (array-ref a7 i))
          (array-ref a8 i))
        (array-ref a9 i)))))

;; `s + (a + b)` pairs, which lower as two folded adds.
(define (pairs13
  [dst : (&mut (Array i64 19))]
  [a0 : (& (Array i64 19))]
  [a1 : (& (Array i64 19))]
  [a2 : (& (Array i64 19))]
  [a3 : (& (Array i64 19))]
  [a4 : (& (Array i64 19))]
  [a5 : (& (Array i64 19))]
  [a6 : (& (Array i64 19))]
  [a7 : (& (Array i64 19))]
  [a8 : (& (Array i64 19))]
  [a9 : (& (Array i64 19))]
  [a10 : (& (Array i64 19))]
  [a11 : (& (Array i64 19))]
  [a12 : (& (Array i64 19))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (+
        (+
          (+
            (+
              (+
                (+ (array-ref a11 i) (array-ref a12 i))
                (+
                  (+ (array-ref a1 i) (array-ref a3 i))
                  (+ (array-ref a2 i) (array-ref a7 i))))
              (+ (array-ref a10 i) (array-ref a5 i)))
            (+ (array-ref a0 i) (array-ref a4 i)))
          (array-ref a9 i))
        (+ (array-ref a6 i) (array-ref a8 i))))))

(define (holds-all? [dst : (& (Array i64 19))] [want : i64]) : bool
  (let
    [ok : bool true]
    [k : i64 0]
    (while (< k 19)
      (when (!= (array-ref dst k) want) (set! ok false))
      (+= k 1))
    ok))

(define (main) : i64
  (let
    [dst (make-array i64 19)]
    [k : i64 0]
    [a0 (make-array i64 19)]
    [a1 (make-array i64 19)]
    [a2 (make-array i64 19)]
    [a3 (make-array i64 19)]
    [a4 (make-array i64 19)]
    [a5 (make-array i64 19)]
    [a6 (make-array i64 19)]
    [a7 (make-array i64 19)]
    [a8 (make-array i64 19)]
    [a9 (make-array i64 19)]
    [a10 (make-array i64 19)]
    [a11 (make-array i64 19)]
    [a12 (make-array i64 19)]
    [a13 (make-array i64 19)]
    (while (< k 19)
      (set! (array-ref a0 k) 1)
      (set! (array-ref a1 k) 2)
      (set! (array-ref a2 k) 4)
      (set! (array-ref a3 k) 8)
      (set! (array-ref a4 k) 16)
      (set! (array-ref a5 k) 32)
      (set! (array-ref a6 k) 64)
      (set! (array-ref a7 k) 128)
      (set! (array-ref a8 k) 256)
      (set! (array-ref a9 k) 512)
      (set! (array-ref a10 k) 1024)
      (set! (array-ref a11 k) 2048)
      (set! (array-ref a12 k) 4096)
      (set! (array-ref a13 k) 8192)
      (+= k 1))
    (when
      (!=
        (sum14
          19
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
          (& a13))
        311277)
      (return 1))
    (add10
      (&mut dst)
      19
      (& a0)
      (& a1)
      (& a2)
      (& a3)
      (& a4)
      (& a5)
      (& a6)
      (& a7)
      (& a8)
      (& a9))
    (unless (holds-all? (& dst) 1023) (return 2))
    (pairs13
      (&mut dst)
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
      19)
    (unless (holds-all? (& dst) 8191) (return 3))
    42))