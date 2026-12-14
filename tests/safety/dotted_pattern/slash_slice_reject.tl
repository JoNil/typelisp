(define (f [xs : (& (Slice i64))]) : i64
  (match xs
    [(slice x/y) 1]
    [_ 2]))

(define (main) : i64
  (let
    [a : (Array i64 1) (array 1)]
    (f (& a))))