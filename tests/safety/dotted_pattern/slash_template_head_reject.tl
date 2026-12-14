(import gen)

(defmacro (is-b [value : Expr]) : Expr
  `(match ,value
    [(gen.K.P (gen/E.B)) 1]
    [_ 2]))

(define (main) : i64
  (is-b (gen.K.P (gen.E.A 1))))