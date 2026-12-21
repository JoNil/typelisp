;; A user `string=?` declaration shadows the compile-time helper inside
;; comptime as at run time, where the call is false.
(define (string=? [_a : String] [_b : String]) : bool
  false)

(define (main) : i64
  (if (comptime (string=? "a" "a"))
    42
    1))