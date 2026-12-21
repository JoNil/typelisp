;; C392 PR10b: SPMD kernels over a dynamic trip count n = 0 .. 2 x width + 1
;; (i64x8: 0..17, f32x16: 0..33), so every tail length runs through the opmask
;; tail mask: i64 selects on an odd bit and on a lane compare, f32 sqrt minus
;; a product, a reduce-sum and a scan with a carry. Each kernel matches its
;; scalar loop and leaves the elements past n untouched. Exits 42 on pass.
(import stdlib.math)

(define (k-odd
  [a : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [n : i64]
  [r : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (if (= (bit-and (array-ref a i) 1) 1)
        (+ (array-ref a i) r)
        (- (array-ref a i) r)))))

(define (k-eq
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [n : i64]
  [r : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (if (= (array-ref a i) (array-ref b i))
        r
        (array-ref b i)))))

(define (k-fsqrt
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [out : (&mut (Slice f32))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (- (math.f32-sqrt (array-ref a i)) (* (array-ref a i) (array-ref b i))))))

(define (k-sum [a : (& (Slice i64))] [n : i64] [r : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) 0 (+ (array-ref a i) r)))

(define (k-scan
  [a : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [n : i64]
  [r : i64]) : unit
  (spmd-scan
    sum
    ([i : i64 0 n] [prefix : i64 r])
    (array-ref a i)
    (set! (array-ref out i) prefix)))

(define (main) : i64
  (let
    [a : (Array i64 40) (make-array i64 40)]
    [b : (Array i64 40) (make-array i64 40)]
    [o : (Array i64 40) (make-array i64 40)]
    [fa : (Array f32 40) (make-array f32 40)]
    [fb : (Array f32 40) (make-array f32 40)]
    [fo : (Array f32 40) (make-array f32 40)]
    [bad : i64 0]
    [i : i64 0]
    [n : i64 0]
    (while (< i 40)
      (set! (array-ref a i) (- (* i 3000000017) 77))
      (set!
        (array-ref b i)
        (if (= (% i 3) 0)
          (array-ref a i)
          (+ (array-ref a i) 1)))
      (set! (array-ref fa i) (* (cast (+ i 1) : f32) (ann 0.75 : f32)))
      (set! (array-ref fb i) (- (cast i : f32) (ann 2.5 : f32)))
      (+= i 1))
    (while (<= n 33)
      (when
        (<= n 17)
        (set! i 0)
        (while (< i 40)
          (set! (array-ref o i) -555)
          (+= i 1))
        (k-odd (& a) (&mut o) n 5)
        (set! i 0)
        (while (< i 40)
          (let
            [x : i64 (array-ref a i)]
            [want : i64
              (cond
                [(>= i n) -555]
                [(= (bit-and x 1) 1) (+ x 5)]
                [else (- x 5)])]
            (when (!= (array-ref o i) want) (set! bad (bit-or bad 1))))
          (+= i 1))
        (set! i 0)
        (while (< i 40)
          (set! (array-ref o i) -555)
          (+= i 1))
        (k-eq (& a) (& b) (&mut o) n 7)
        (set! i 0)
        (while (< i 40)
          (let
            [want : i64
              (cond
                [(>= i n) -555]
                [(= (array-ref a i) (array-ref b i)) 7]
                [else (array-ref b i)])]
            (when (!= (array-ref o i) want) (set! bad (bit-or bad 2))))
          (+= i 1))
        (set! i 0)
        (while (< i 40)
          (set! (array-ref o i) -555)
          (+= i 1))
        (k-scan (& a) (&mut o) n 13)
        (let
          [run : i64 13]
          (set! i 0)
          (while (< i 40)
            (when (< i n) (set! run (+ run (array-ref a i))))
            (when
              (!=
                (array-ref o i)
                (if (< i n)
                  run
                  -555))
              (set! bad (bit-or bad 4)))
            (+= i 1)))
        (let
          [t : i64 0]
          (set! i 0)
          (while (< i n)
            (set! t (+ t (+ (array-ref a i) 3)))
            (+= i 1))
          (when (!= (k-sum (& a) n 3) t) (set! bad (bit-or bad 8)))))
      (set! i 0)
      (while (< i 40)
        (set! (array-ref fo i) (ann -9.0 : f32))
        (+= i 1))
      (k-fsqrt (& fa) (& fb) (&mut fo) n)
      (set! i 0)
      (while (< i 40)
        (let
          [want : f32
            (if (< i n)
              (-
                (math.f32-sqrt (array-ref fa i))
                (* (array-ref fa i) (array-ref fb i)))
              (ann -9.0 : f32))]
          (when
            (!= (math.f32-to-bits (array-ref fo i)) (math.f32-to-bits want))
            (set! bad (bit-or bad 16))))
        (+= i 1))
      (+= n 1))
    (if (= bad 0)
      42
      bad)))