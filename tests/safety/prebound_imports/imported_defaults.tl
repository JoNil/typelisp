(import stdlib.cpu.cpuid)

(define (answer) : i64
  (let
    [regs : (Tuple i32 i32 i32 i32) (cpuid 0 0)]
    (+ (cast (tuple-ref regs 0) : i64) (xgetbv 0))))