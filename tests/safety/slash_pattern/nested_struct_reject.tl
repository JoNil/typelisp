(import gen)

(define (main) : i64
  (match (gen.K.Q (gen.S 40 2))
    [(gen.K.Q (gen/S a b)) (+ a b)]
    [_ 2]))