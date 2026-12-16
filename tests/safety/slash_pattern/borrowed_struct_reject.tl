(import gen)

(define (main) : i64
  (let
    [s : gen.S (gen.S 40 2)]
    (match (& s)
      [(gen/S a b) (+ a b)])))