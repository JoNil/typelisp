(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-arena) : Expr
  `(let
    [a : arena.Arena (arena.make)]
    (ti.spawn
      (lambda () : i64
        (in-arena a (string.string-length (string.append "a" "b")))))))

(define (main) : i64
  (match (spawn-arena)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))