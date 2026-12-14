(import gen)

(define (main) : i64
  (match (gen.K.P (gen.E.A 1))
    [(gen.K.P gen/E.B) 1]
    [_ 2]))