(define (main) : i64
  (let
    [f : bool true]
    (unsafe
      (ptr-write! (ptr-addr-of f) false))
    (while f
      (return 1))
    0))