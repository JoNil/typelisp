(module dep)

(import ydep.cpuid)

(define g
  cpuid)

(define (f) : i64
  (let
    [_bad (g 0 0)]
    40))