(import stdlib.cpu.cpuid)

(define (n-cpu3) : i64
  (if (= (cast (tuple-ref (cpuid 0 0) 0) : i64) 7)
    41
    42))