(import stdlib.io)
(import stdlib.iterator)

;: SPEC safe-code contract: a cursor that is not negative because it wrapped below
;: the i64 minimum still traps past the end (#12446).
(define (walk [xs : (& (__tl_dyn-array i64))] [y : i64]) : i64
  (let
    [len : i64 (array-length xs)]
    [p : i64 0]
    [k : i64 0]
    [s : i64 0]
    (when
      (> len 0)
      (when
        (< y len)
        (while (>= p 0)
          (set! s (+ (* s 3) (array-ref xs p)))
          (+= k 1)
          (set! p y)
          (let
            [j : i64 0]
            (while (and (< j (bit-and k 1)) (!= (array-ref xs j) 7))
              (+= s j)
              (set! p (- p 9223372036854775807))
              (+= j 1))))))
    s))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 2))]
    (for [i (iterator.range 0 (+ a 2))]
      (set! (array-ref xs i) (+ i 70)))
    (io.println "{}" (walk (& xs) (+ a 1)))
    (io.println "{}" (walk (& xs) (+ a -9223372036854775790)))
    0))