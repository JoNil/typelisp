(module dep)

(define (ordinary [s : String]) : i64
  40)

(define g
  ordinary)

(define (f) : i64
  (g "abcd"))