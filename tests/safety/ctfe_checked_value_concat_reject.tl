;; A module-level function value named `concat` shadows the compile-time helper
;; inside comptime as at run time, where the call returns its first argument.
(import stdlib.string.string-length)

(define (first [a : String] [_b : String]) : String
  a)

(define concat : (-> String String String)
  first)

(define (main) : i64
  (comptime (+ (string-length (concat "ab" "cd")) 38)))