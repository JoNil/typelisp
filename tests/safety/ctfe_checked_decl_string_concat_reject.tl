;; A user `string-concat` declaration shadows the compile-time helper inside
;; comptime as at run time, where the call returns its first argument.
(import stdlib.string)

(define (string-concat [a : String] [_b : String]) : String
  a)

(define (main) : i64
  (comptime (+ (string.string-length (string-concat "ab" "cd")) 38)))