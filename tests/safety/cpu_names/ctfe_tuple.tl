(import stdlib.comptime)
(import stdlib.cpu.cpuid)

(defmacro (host) : Expr
  (comptime.expr-int (cast (tuple-ref (cpuid 0 0) 0) : i64)))

(define (main) : i64
  0)