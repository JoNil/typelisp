(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-atomic-destroy-early) : Expr
  `(let
    [a : arena.Arena (arena.make-atomic)]
    (match (ti.spawn
      (lambda () : i64
        (in-arena a (string.string-length (string.append "a" "b")))))
      [(ti.I64SpawnOk h)
        (arena.destroy-safe! a)
        (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _)
        (arena.destroy-safe! a)
        -2])))

(define (main) : i64
  (spawn-atomic-destroy-early))