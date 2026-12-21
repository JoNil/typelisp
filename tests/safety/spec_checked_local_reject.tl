;; A runtime parameter named like a builtin is not capturable at comptime.
(define (g [comptime n : i64]) : i64
  n)

(define (f [string-length : (-> String i64)]) : i64
  (g (string-length "abcd")))

(define (main) : i64
  (f
    (lambda ([_x : String]) : i64
      42)))