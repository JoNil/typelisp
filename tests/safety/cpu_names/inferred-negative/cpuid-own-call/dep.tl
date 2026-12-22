(module dep)

(define (cpuid [n : i64]) : bool
  false)

(define g
  (let
    [_bad (cpuid 0 0)]
    (cast 40 : i64)))

(define (f) : i64
  g)