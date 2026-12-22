;; A dependency cannot see the entry module’s cpuid (#9687).
(import entry_value_scope_c8_cpuid_tuple_builtin_kept_n)

(define (cpuid [a : i64] [b : i64]) : (Tuple i32 i32 i32 i32)
  (tuple 7 7 7 7))

(define (main) : i64
  (entry_value_scope_c8_cpuid_tuple_builtin_kept_n.n-cpu3))