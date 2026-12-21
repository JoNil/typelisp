;; A module-level function value named `string=?` shadows the compile-time
;; helper inside comptime as at run time, where the call is false.
(define (never [_a : String] [_b : String]) : bool
  false)

(define string=? : (-> String String bool)
  never)

(define (main) : i64
  (if (comptime (string=? "ab" "ab"))
    42
    40))