;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Uniform floats and slices share one foreach helper call (#12477).
(define (put
  [x : f64]
  [a : (&mut (Slice f64))]
  [y : f64]
  [b : (& (Slice f64))]
  [z : f64]
  [i : i64]
  [v : f64]) : unit
  (set!
    (array-ref a i)
    (+
      (+ (+ (+ v x) (* y (cast 10 : f64))) (* z (cast 100 : f64)))
      (array-ref b i))))

(define (plain [a : (&mut (Slice f64))] [b : (& (Slice f64))] [n : i64]) : unit
  (let
    [x : f64 (cast 1 : f64)]
    [y : f64 (cast 2 : f64)]
    [z : f64 (cast 3 : f64)]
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
        (put x a y b z i (array-ref b i))))))

(define (masked [a : (&mut (Slice f64))] [b : (& (Slice f64))] [n : i64]) : unit
  (let
    [x : f64 (cast 1 : f64)]
    [y : f64 (cast 2 : f64)]
    [z : f64 (cast 3 : f64)]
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
          (put x a y b z i (array-ref b i))
          unit)))))

(define (check [masked? : bool] [end : i64]) : bool
  (let
    [a (make-array f64 48)]
    [b (make-array f64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (cast (* 3 k) : f64))
      (set! k (+ k 1)))
    (if masked?
      (masked (&mut a) (& b) 32)
      (plain (&mut a) (& b) 32))
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref a k) : i64)
          (if (< k end)
            (+ (* 6 k) 321)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (main) : i64
  (unless (check false 32) (return 1))
  (unless (check true 9) (return 2))
  42)