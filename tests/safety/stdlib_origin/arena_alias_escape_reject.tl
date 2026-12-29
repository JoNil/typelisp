;; #12654: nor may a user module's `Arena` be the target of with-escape.
(import arena_alias_lib as arena)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (with-escape a 1)))