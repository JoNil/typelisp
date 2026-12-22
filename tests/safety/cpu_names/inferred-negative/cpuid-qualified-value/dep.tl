(module dep)

(import ydep)

(define g
  ydep.cpuid)

(define (f) : i64
  (let
    [_bad (g 0 0)]
    40))