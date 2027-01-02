;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Uniform integers use up the argument registers of a foreach helper, so a slice
;; and the integer after it arrive on the stack (#12477).
(define (put
  [p : i64]
  [q : i64]
  [r : i64]
  [s : i64]
  [t : i64]
  [a : (&mut (Slice i64))]
  [b : (& (Slice i64))]
  [z : i64]
  [i : i64]
  [v : i64]) : unit
  (if (> v 45)
    (set! (array-ref a i) (+ (+ v (+ p (* 10 q))) (* 100 (+ r (+ s (+ t z))))))
    (set! (array-ref a i) (+ v (array-ref b i)))))

(define (run
  [a : (&mut (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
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
      (put 1 2 n 4 5 a b end i (+ i 40))))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (put 1 2 n 4 5 a b end i (+ i 40))
        unit))))

(define (main) : i64
  (let
    [a (make-array i64 40)]
    [b (make-array i64 40)]
    [k : i64 0]
    (while (< k 40)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run (&mut a) (& b) 16 25)
    (set! k 0)
    (while (< k 40)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (if (> k 5)
              (+ (+ k 40) 5021)
              (+ (+ k 40) (* 3 k)))
            0))
        (return (+ k 1)))
      (set! k (+ k 1)))
    42))