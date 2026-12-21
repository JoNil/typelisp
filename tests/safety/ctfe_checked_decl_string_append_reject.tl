;; A user `string-append` declaration shadows the compile-time helper inside
;; comptime as at run time, where the call returns its first argument.
(import stdlib.string)

(define (string-append [a : String] [_b : String]) : String
  a)

(define (main) : i64
  (comptime (+ (string.string-length (string-append "ab" "cd")) 38)))