(import stdlib.comptime)

(defmacro (make-family [name : Expr]) : Module
  (let
    [module-name : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(begin
      (module ,module-name)
      (define (keep) : i64
        0)
      (define (cpuid [_b : bool]) : i64
        42)
      (define (xgetbv [_b : bool]) : i64
        42))))