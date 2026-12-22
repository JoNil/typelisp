(module dep)

(define (xgetbv [r : (& i64)]) : i64
  (deref r))

(define g : (-> i64 i64)
  xgetbv)

(define (f) : i64
  (g 5))