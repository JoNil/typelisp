(import stdlib.arena)

(define (main) : i64
  (let
    [a1 (arena.make-atomic)]
    [f1
      (lambda ([v : (in a1 (Box i64))]) : (in a1 (Box i64))
        v)]
    [f2
      (lambda ([_v : (in a1 (Box i64))]) : (Box i64)
        (box 0))]
    [_ (array f2 f1)]
    0))