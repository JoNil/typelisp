(import nested.gen as deep)
(import other)
(import gen)

(define (main) : i64
  (if (and
    (gen.own)
    (other.own)
    (deep.own)
    (= (gen.take (gen.E.A 42)) 42)
    (= (other.take (other.E.A 42)) 42)
    (= (gen.expand 42) 42)
    (= (other.expand 42) 42)
    (deep.expand 42)
    (match (deep.E.A 42)
      [(deep.E.A n) (= (- n 43) 255)]
      [_ false]))
    42
    1))