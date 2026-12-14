(import gen)

(define (main) : i64
  (let
    [k : gen.K (gen.K.P (gen.E.A 1))]
    (match (& k)
      [(gen.K.P gen/B) 1]
      [_ 2])))