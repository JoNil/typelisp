;; #12654: a user module imported `as arena` makes no arenas.
(import arena_alias_lib as arena)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [b : (Box i64) (in-arena a (box 77))]
    (deref b)))