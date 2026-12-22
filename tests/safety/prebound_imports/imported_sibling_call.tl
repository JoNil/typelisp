(import stdlib.cpu.cpuid)

(define (answer) : i64
  (cpuid true))