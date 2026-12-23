(module dep)

(define (cpuid-eax [r : (& i64)] [_n : i64]) : i64
  (deref r))

(define g
  cpuid-eax)

(define (f) : i64
  (g 5 0))