(module dep)

(define (cpuid [n : i64]) : bool
  false)

(define g
  cpuid)

(define (f) : i64
  (let
    [_bad (g 0 0)]
    40))