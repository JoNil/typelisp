(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-with-ordinary-arena) : Expr
  `(with
    ([a (arena.make) arena.destroy-safe!])
    (match (ti.spawn
      (lambda () : i64
        (in-arena a (string.string-length (string.append "a" "b")))))
      [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _) -2])))

(define (main) : i64
  (spawn-with-ordinary-arena))