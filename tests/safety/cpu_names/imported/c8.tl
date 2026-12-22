(import c8_dep)

(define (cpuid [a : i64] [b : i64]) : (Tuple i32 i32 i32 i32)
  (tuple 7 7 7 7))

(define (main) : i64
  (c8_dep.n-cpu3))