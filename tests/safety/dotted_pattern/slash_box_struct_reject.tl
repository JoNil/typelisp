(import gen)

(define (main) : i64
  (match (box (gen.S 40 2))
    [(box (gen/S a b)) (+ a b)]))