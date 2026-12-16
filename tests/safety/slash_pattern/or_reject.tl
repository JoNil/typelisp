(import gen)

(define (main) : i64
  (match (gen.K.P gen.E.B)
    [(gen.K.P (or gen/B gen.E.C)) 1]
    [_ 2]))