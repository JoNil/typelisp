(import stdlib.io)
(import stdlib.iterator)

(define (fill [xs : (&mut (Slice i64))] [n : i64]) : u64
  (let
    [last : u64 0]
    (for [i (iterator.range 0 n)]
      (set! last (cast i : u64))
      (set! (array-ref xs i) 7))
    last))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (Array i64 6) (array 1 2 3 4 5 6)]
    (io.println "{}" (fill (&mut xs) (+ a 5)))
    0))