(import stdlib.io)
(import stdlib.iterator)

(define (f
  [xs : (&mut (__tl_dyn-array i64))]
  [m : i64]
  [_d : i64]
  [n : i64]
  [h : i64]) : i64
  (let
    [q : i64 (/ m 3)]
    [cap : i64 m]
    [s : i64 (array-ref xs (bit-and q 3))]
    [c : i64 h]
    (let
      [go : bool true]
      [i : i64 0]
      (while go
        (let
          [mask : i64 (cast (/ (cast cap : u64) (cast 3 : u64)) : i64)]
          (set! (array-ref xs (bit-and c mask)) 77)
          (set! c (+ (* c 5) 3))
          (+= i 1)
          (when (>= i n) (set! cap (+ cap 9)) (break)))))
    (+ s (+ cap q))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 7))]
    (for [i (iterator.range 0 (+ a 7))]
      (begin
        (set! (array-ref xs i) (+ i 10))
        unit))
    (io.println "{}" (f (&mut xs) (+ a 8) (+ a 2) 6 (+ a 40)))
    (io.println "{}" (f (&mut xs) (- 0 a) (+ a 2) 6 (+ a 40)))
    0))