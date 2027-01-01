;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Out-of-line foreach helpers read through a (& (Slice T)) parameter, in the
;; plain body and under a masked `if` (#12477).
(define (get-i64 [b : (& (Slice i64))] [i : i64]) : i64
  (+ (+ (+ (+ (+ (+ (+ (array-ref b i) 1) 2) 3) 4) 5) 6) 7))

(define (plain-i64 [a : (&mut (Slice i64))] [b : (& (Slice i64))] [n : i64]) : unit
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
      (set! (array-ref a i) (get-i64 b i)))))

(define (masked-i64 [a : (&mut (Slice i64))] [b : (& (Slice i64))] [n : i64]) : unit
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
      (if (< i 9)
        (set! (array-ref a i) (get-i64 b i))
        (set! (array-ref a i) 0)))))

(define (check-i64 [masked? : bool] [end : i64]) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (if masked?
      (masked-i64 (&mut a) (& b) 32)
      (plain-i64 (&mut a) (& b) 32))
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref a k) : i64)
          (if (< k end)
            (+ (* 3 k) 28)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (get-i32 [b : (& (Slice i32))] [i : i64]) : i32
  (+
    (+
      (+
        (+
          (+
            (+ (+ (array-ref b i) (cast 1 : i32)) (cast 2 : i32))
            (cast 3 : i32))
          (cast 4 : i32))
        (cast 5 : i32))
      (cast 6 : i32))
    (cast 7 : i32)))

(define (plain-i32 [a : (&mut (Slice i32))] [b : (& (Slice i32))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref a i) (get-i32 b i))))

(define (check-i32 [end : i64]) : bool
  (let
    [a (make-array i32 48)]
    [b (make-array i32 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (cast (* 3 k) : i32))
      (set! k (+ k 1)))
    (plain-i32 (&mut a) (& b) 32)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref a k) : i64)
          (if (< k end)
            (+ (* 3 k) 28)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (get-f64 [b : (& (Slice f64))] [i : i64]) : f64
  (+
    (+
      (+
        (+
          (+
            (+ (+ (array-ref b i) (cast 1 : f64)) (cast 2 : f64))
            (cast 3 : f64))
          (cast 4 : f64))
        (cast 5 : f64))
      (cast 6 : f64))
    (cast 7 : f64)))

(define (plain-f64 [a : (&mut (Slice f64))] [b : (& (Slice f64))] [n : i64]) : unit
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
      (set! (array-ref a i) (get-f64 b i)))))

(define (masked-f64 [a : (&mut (Slice f64))] [b : (& (Slice f64))] [n : i64]) : unit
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
      (if (< i 9)
        (set! (array-ref a i) (get-f64 b i))
        (set! (array-ref a i) (cast 0 : f64))))))

(define (check-f64 [masked? : bool] [end : i64]) : bool
  (let
    [a (make-array f64 48)]
    [b (make-array f64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (cast (* 3 k) : f64))
      (set! k (+ k 1)))
    (if masked?
      (masked-f64 (&mut a) (& b) 32)
      (plain-f64 (&mut a) (& b) 32))
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref a k) : i64)
          (if (< k end)
            (+ (* 3 k) 28)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (get-f32 [b : (& (Slice f32))] [i : i64]) : f32
  (+
    (+
      (+
        (+
          (+
            (+ (+ (array-ref b i) (cast 1 : f32)) (cast 2 : f32))
            (cast 3 : f32))
          (cast 4 : f32))
        (cast 5 : f32))
      (cast 6 : f32))
    (cast 7 : f32)))

(define (plain-f32 [a : (&mut (Slice f32))] [b : (& (Slice f32))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref a i) (get-f32 b i))))

(define (check-f32 [end : i64]) : bool
  (let
    [a (make-array f32 48)]
    [b (make-array f32 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (cast (* 3 k) : f32))
      (set! k (+ k 1)))
    (plain-f32 (&mut a) (& b) 32)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref a k) : i64)
          (if (< k end)
            (+ (* 3 k) 28)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (main) : i64
  (unless (check-i64 false 32) (return 1))
  (unless (check-i64 true 9) (return 2))
  (unless (check-f64 false 32) (return 3))
  (unless (check-f64 true 9) (return 4))
  (unless (check-i32 32) (return 5))
  (unless (check-f32 32) (return 6))
  42)