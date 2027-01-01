(import stdlib.arena)

(define (call-untagged [f : (-> (Box i64) i64)] [v : (Box i64)]) : i64
  (f v))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [f
      (lambda ([v : (in a1 (Box i64))]) : i64
        (deref v))]
    (call-untagged f (box 7))))