(module dep)

(define (xgetbv [s : String]) : i64
  40)

(define g
  (xgetbv "abcd"))

(define (f) : i64
  g)