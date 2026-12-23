;; #12654: nor may its type be the target of with-escape.
(import arena_lib as arena)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (with-escape a 1)))