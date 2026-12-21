;; A module-level function value named `string-append` shadows the compile-time
;; helper inside comptime as at run time, where the call returns its first
;; argument.
(define (first [a : String] [_b : String]) : String
  a)

(define string-append : (-> String String String)
  first)

(define (main) : i64
  (comptime (+ (string-length (string-append "ab" "cd")) 38)))