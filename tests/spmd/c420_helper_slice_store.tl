;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Out-of-line foreach helpers store through a (&mut (Slice T)) parameter, in the
;; plain body and under a masked `if` (#12477). A slice reference takes two
;; argument words. Elements outside the written range must stay zero.
(define (put-i64 [a : (&mut (Slice i64))] [i : i64] [x : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ (+ (+ x 1) 2) 3) 4) 5) 6) 7)))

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
      (put-i64 a i (array-ref b i)))))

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
        (put-i64 a i (array-ref b i))
        unit))))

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

(define (put-f64 [a : (&mut (Slice f64))] [i : i64] [x : f64]) : unit
  (set!
    (array-ref a i)
    (+
      (+
        (+
          (+
            (+ (+ (+ x (cast 1 : f64)) (cast 2 : f64)) (cast 3 : f64))
            (cast 4 : f64))
          (cast 5 : f64))
        (cast 6 : f64))
      (cast 7 : f64))))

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
      (put-f64 a i (array-ref b i)))))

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
        (put-f64 a i (array-ref b i))
        unit))))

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

(define (main) : i64
  (unless (check-i64 false 32) (return 1))
  (unless (check-i64 true 9) (return 2))
  (unless (check-f64 false 32) (return 3))
  (unless (check-f64 true 9) (return 4))
  42)