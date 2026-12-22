(import stdlib.cpu.cpuid)

(define (n-cpu2) : i64
  (cpuid 0 0))