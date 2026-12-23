;; #12654: a module that only has the name `stdlib.arena` makes no arenas.
(import arena_lib as arena)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    (deref b)))