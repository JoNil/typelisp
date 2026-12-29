(import stdlib.io)

(define (read-four [xs : (& (Slice i64))] [i : i64]) : i64
  (let
    [a (array-ref xs (+ i 1))]
    [b (array-ref xs i)]
    [c (array-ref xs (+ i 2))]
    [d (array-ref xs (+ i 3))]
    (+ a b c d)))

(define (main) : i64
  (let
    [xs : (Array i64 4) (array 1 2 3 4)]
    (read-four (& xs) (- (io.arg-count) 2))))