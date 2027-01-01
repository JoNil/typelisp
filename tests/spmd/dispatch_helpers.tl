;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; #12808: the helpers and closures of a `defdispatch` variant have the variant's
;; SIMD mode, whatever the build's. Each kernel is dispatched twice: to AVX2 at
;; most, and to the best mode there is. `main` returns the number of the first
;; kernel with a wrong lane, or 42.
(define (varying-h [x : i64] [k : i64]) : i64
  (+ (+ (+ (+ (+ (+ (+ x k) 1) 2) 3) 4) 5) (* x 2)))

(define (mask-h [x : i64] [m : bool] [k : i64]) : i64
  (if m
    (+ (+ (+ (+ x 1) 2) 3) k)
    (+ (+ (+ (+ x 5) 6) k) 7)))

(define (test-h [x : i64] [k : i64]) : bool
  (< (+ (+ (+ (+ (+ (+ x 1) 2) 3) 4) 5) (* x 2)) k))

(define (nested-h [x : i64] [k : i64]) : i64
  (+ (+ (varying-h x k) (varying-h (+ x 1) 3)) (* x k)))

(define (stack-h
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [x : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]) : i64
  (+
    a
    (+
      (* 2 b)
      (+ (* 3 c) (+ (* 4 d) (+ (* 5 e) (+ (* 6 f) (+ (* 7 g) (+ (* 8 h) x)))))))))

(define (values! [out : (&mut (Slice i64))] [a : (& (Slice i64))] [n : i64]) : unit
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
      (let
        [x : i64 (array-ref a i)]
        (set!
          (array-ref out i)
          (+ (varying-h x 7) (* 1000 (stack-h n 2 3 4 x 5 6 7 8))))))))

(define (masks! [out : (&mut (Slice i64))] [a : (& (Slice i64))] [n : i64]) : unit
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
      (let
        [x : i64 (array-ref a i)]
        (set!
          (array-ref out i)
          (+
            (mask-h x (< x 6) 7)
            (if (test-h x 33)
              1000
              2000)))))))

(define (nests! [out : (&mut (Slice i64))] [a : (& (Slice i64))] [n : i64]) : unit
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
      (set! (array-ref out i) (nested-h (array-ref a i) 7)))))

(define (closure! [out : (&mut (Slice i64))] [a : (& (Slice i64))] [n : i64]) : unit
  (let
    [run
      (lambda ([o : (&mut (Slice i64))] [b : (& (Slice i64))] [k : i64]) : unit
        (foreach
          ([i : i64 0 k])
          (let
            [_
              (cfg
                call
                (begin
                  (while (< (program-index) 0)
                    unit)
                  (program-index))
                0)]
            (set! (array-ref o i) (varying-h (array-ref b i) 7)))))]
    (run out a 3)
    (run out a n)))

;; Only `bool` lanes, whose size does not tell the mode.
(define (flags! [out : (&mut (Slice bool))] [a : (& (Slice bool))] [n : i64]) : unit
  (let
    [run
      (lambda ([o : (&mut (Slice bool))] [b : (& (Slice bool))] [k : i64]) : unit
        (foreach ([i : i64 0 k]) (set! (array-ref o i) (not (array-ref b i)))))]
    (run out a 3)
    (run out a n)))

(defdispatch values-avx2! (scalar values!) (avx2 values!))

(defdispatch values-best! (scalar values!) (avx2 values!) (avx512 values!))

(defdispatch masks-avx2! (scalar masks!) (avx2 masks!))

(defdispatch masks-best! (scalar masks!) (avx2 masks!) (avx512 masks!))

(defdispatch nests-avx2! (scalar nests!) (avx2 nests!))

(defdispatch nests-best! (scalar nests!) (avx2 nests!) (avx512 nests!))

(defdispatch closure-avx2! (scalar closure!) (avx2 closure!))

(defdispatch closure-best! (scalar closure!) (avx2 closure!) (avx512 closure!))

(defdispatch flags-avx2! (scalar flags!) (avx2 flags!))

(defdispatch flags-best! (scalar flags!) (avx2 flags!) (avx512 flags!))

(define (want [kernel : i64] [x : i64]) : i64
  (cond
    [(= kernel 0) (+ (+ 22 (* 3 x)) (* 1000 (+ x 241)))]
    [(= kernel 1)
      (+
        (if (< x 6)
          (+ x 13)
          (+ x 25))
        (if (< (+ 15 (* 3 x)) 33)
          1000
          2000))]
    [(= kernel 2) (+ 43 (* 13 x))]
    [else (+ 22 (* 3 x))]))

(define (lanes-ok? [out : (& (Slice i64))] [kernel : i64]) : bool
  (let
    [i : i64 0]
    [ok : bool true]
    (while (< i 40)
      (when
        (!=
          (array-ref out i)
          (if (< i 38)
            (want kernel i)
            0))
        (set! ok false))
      (set! i (+ i 1)))
    ok))

(define (kernel-ok? [kernel : i64] [best : bool] [a : (& (Slice i64))]) : bool
  (let
    [out (make-array i64 40)]
    (cond
      [(= kernel 0)
        (if best
          (values-best! (&mut out) a 38)
          (values-avx2! (&mut out) a 38))]
      [(= kernel 1)
        (if best
          (masks-best! (&mut out) a 38)
          (masks-avx2! (&mut out) a 38))]
      [(= kernel 2)
        (if best
          (nests-best! (&mut out) a 38)
          (nests-avx2! (&mut out) a 38))]
      [else
        (if best
          (closure-best! (&mut out) a 38)
          (closure-avx2! (&mut out) a 38))])
    (lanes-ok? (& out) kernel)))

(define (flags-ok? [best : bool]) : bool
  (let
    [a (make-array bool 150)]
    [out (make-array bool 150)]
    [i : i64 0]
    [ok : bool true]
    (while (< i 150)
      (set! (array-ref a i) (= (bit-and i 3) 0))
      (set! i (+ i 1)))
    (if best
      (flags-best! (&mut out) (& a) 141)
      (flags-avx2! (&mut out) (& a) 141))
    (set! i 0)
    (while (< i 150)
      (when
        (!=
          (array-ref out i)
          (if (< i 141)
            (!= (bit-and i 3) 0)
            false))
        (set! ok false))
      (set! i (+ i 1)))
    ok))

(define (main) : i64
  (let
    [a (make-array i64 40)]
    [i : i64 0]
    (while (< i 40)
      (set! (array-ref a i) i)
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i 4)
      (when (not (kernel-ok? i false (& a))) (return (+ 1 i)))
      (when (not (kernel-ok? i true (& a))) (return (+ 11 i)))
      (set! i (+ i 1)))
    (when (not (flags-ok? false)) (return 5))
    (when (not (flags-ok? true)) (return 15))
    42))