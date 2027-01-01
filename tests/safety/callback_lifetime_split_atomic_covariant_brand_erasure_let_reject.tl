(import stdlib.arena)

(define (main) : i64
  (let
    [a1 (arena.make-atomic)]
    [b1 (in-arena a1 (box 42))]
    [f
      (lambda ([v : (in a1 (Box i64))]) : (in a1 (Box i64))
        v)]
    [g : (-> (in a1 (Box i64)) (Box i64)) f]
    [u (g b1)]
    (arena.destroy-safe! a1)
    (deref u)))