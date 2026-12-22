(import c2b_dep)

(define (cpuid [a : i64] [b : i64]) : i64
  7)

(define (main) : i64
  (c2b_dep.n-cpu2))