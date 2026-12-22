;; #12645: a renamed spawn and join are the real ones: the task may read an
;; atomic arena, and the join frees it.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import stdlib.thread.join-string as finish)
(import stdlib.thread.spawn-string as go)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 123))]
    [r : i64
      (match (go
        (lambda () : String
          (string.int->string (deref b))))
        [(thread.ThreadStringSpawnErr _) 1]
        [(thread.ThreadStringSpawnOk h)
          (match (finish h)
            [(thread.ThreadStringJoinOk text) (string.string-length text)]
            [(thread.ThreadStringJoinErr _) 2])])]
    (arena.destroy-safe! a)
    (* r 14)))