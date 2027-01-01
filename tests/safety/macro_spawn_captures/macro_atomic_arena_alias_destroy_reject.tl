(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-atomic-alias-destroy-early) : Expr
  `(let
    [a (arena.make-atomic)]
    [b a]
    (match (ti.spawn
      (lambda () : i64
        (in-arena b (string.string-length (string.append "a" "b")))))
      [(ti.I64SpawnOk h)
        (arena.destroy-safe! b)
        (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _)
        (arena.destroy-safe! b)
        -2])))

(define (main) : i64
  (spawn-atomic-alias-destroy-early))