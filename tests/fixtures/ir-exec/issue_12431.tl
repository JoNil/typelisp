(import stdlib.io)
(import stdlib.iterator)

(define (inner
  [xs : (&mut (__tl_dyn-array i64))]
  [r-max : i64]
  [s : i64]
  [n : i64]
  [p : i64]) : unit
  (for [r (iterator.range 0 r-max)]
    (let
      [i : i64 s]
      [go : bool true]
      (while go
        (begin
          (if (> (array-ref xs r) p)
            (set! (array-ref xs r) (- (array-ref xs r) p))
            (set! (array-ref xs r) (+ (array-ref xs r) 5)))
          (+= i 1)
          (set! go (< i n)))))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 6))]
    (for [i (iterator.range 0 (+ a 6))]
      (set! (array-ref xs i) (* i 3)))
    (inner (&mut xs) (+ a 5) (+ a 3) (+ a 3) 7)
    (for [i (iterator.range 0 (array-length xs))]
      (io.print "{} " (array-ref xs i)))
    (io.println "")
    0))