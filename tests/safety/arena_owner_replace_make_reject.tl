;; #13263: even with (arena.make), replace! on a tracked arena owner local
;; returns the old handle as an untracked value while keeping the owner live.
(import stdlib.arena)
(import stdlib.string)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [old (replace! a (arena.make))]
    (in-arena old (string.string-length (string.append "aa" "bb")))))