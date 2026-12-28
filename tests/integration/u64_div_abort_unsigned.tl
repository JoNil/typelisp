(import stdlib.io)
(import stdlib.string)

(define (do-u64-div [a : u64] [b : u64]) : u64
  (/ a b))

(define (do-u64-rem [a : u64] [b : u64]) : u64
  (% a b))

(define (do-i64-div [a : i64] [b : i64]) : i64
  (/ a b))

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    [u-max : u64 (cast 18446744073709551615 : u64)]
    [i-min : i64 (cast 0x8000000000000000 : i64)]
    (cond
      [(= mode 0) (cast (do-u64-div u-max (cast 0 : u64)) : i64)]
      [(= mode 1) (cast (do-u64-rem u-max (cast 0 : u64)) : i64)]
      [(= mode 2) (do-i64-div -1 0)]
      [else (do-i64-div i-min -1)])))