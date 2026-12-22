(module dep)

(define (ordinary [s : String]) : i64
  40)

(define g
  (ordinary "abcd"))

(define (f) : i64
  g)