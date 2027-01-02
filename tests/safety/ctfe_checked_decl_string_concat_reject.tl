;; A user `string-concat` declaration is not a compile-time helper inside
;; comptime and the call returns its first argument at run time.
(import stdlib.string)

(define (string-concat [a : String] [_b : String]) : String
  a)

(define (main) : i64
  (comptime (+ (string.string-length (string-concat "ab" "cd")) 38)))