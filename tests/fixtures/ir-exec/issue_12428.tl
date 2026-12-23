(import stdlib.io)
(import stdlib.iterator)

(define (f [q0 : i64] [n : i64] [m : i64]) : i64
  (let
    [q : i64 q0]
    [i : i64 0]
    [s : i64 1]
    (while (< i n)
      (for [k (iterator.range 0 m)]
        (set! s (bit-xor (* s 7) (+ q k))))
      (+= q 3)
      (+= i 1))
    s))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    (io.println "{}" (f (- 9223372036854775807 (+ a 5)) 10 (+ a 1)))
    0))