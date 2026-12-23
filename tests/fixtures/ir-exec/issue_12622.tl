(import stdlib.io)

(define (f [xs : (& (Array i64 8))] [n : i64]) : i64
  (let
    [ok : bool true]
    [i : i64 0]
    (while (and (< i n) ok)
      (begin
        (when (= (array-ref xs i) 13) (set! ok false))
        (+= i 1)))
    i))

(define (main) : i64
  (let
    [xs : (Array i64 8) (array 0 13 26 7 20 1 14 27)]
    (io.println "{}" (f (& xs) (+ (io.arg-count) 6)))
    0))