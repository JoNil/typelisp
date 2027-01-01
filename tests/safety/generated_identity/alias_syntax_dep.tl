(import stdlib.comptime.Expr as Syntax)

(defmacro (emit [n : Syntax]) : Module
  `(begin
    (module demo.generated)
    (define (answer) : i64
      ,n)))