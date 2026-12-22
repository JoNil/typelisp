(import defs.xgetbv as cpuid)

(define (answer) : i64
  (let
    [_ignored (cpuid 0 0)]
    42))