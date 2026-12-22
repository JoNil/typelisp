(import stdlib.cpu.cpuid)

(define (n-cpu) : i64
  (if (>= (cast (tuple-ref (cpuid 0 0) 0) : i64) 0)
    42
    41))