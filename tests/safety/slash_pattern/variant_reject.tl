(import gen)

(define (main) : i64
  (match (gen.E.A 1)
    [(gen/E.A n) n]
    [_ 2]))