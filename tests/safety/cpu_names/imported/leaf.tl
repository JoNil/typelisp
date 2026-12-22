(import stdlib.cpu.cpuid)

(define (user-leaf) : i64
  (cast (tuple-ref (cpuid 0 0) 0) : i64))