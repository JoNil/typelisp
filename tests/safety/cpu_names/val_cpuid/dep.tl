(module dep)

(define (cpuid [r : (& i64)] [_n : i64]) : i64
  (deref r))

(define g
  cpuid)

(define (f) : i64
  (begin
    (g 5 0)
    1))