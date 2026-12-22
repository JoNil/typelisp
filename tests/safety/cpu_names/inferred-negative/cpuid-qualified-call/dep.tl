(module dep)

(import ydep)

(define g
  (let
    [_bad (ydep.cpuid 0 0)]
    (cast 40 : i64)))

(define (f) : i64
  g)