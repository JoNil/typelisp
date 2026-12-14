(import gen)

(define (main) : i64
  (match (gen.E.A 1)
    [gen/B 1]
    [_ 2]))