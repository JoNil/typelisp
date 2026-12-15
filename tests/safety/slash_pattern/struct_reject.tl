(import gen)

(define (main) : i64
  (match (gen.S 40 2)
    [(gen/S a b) (+ a b)]))