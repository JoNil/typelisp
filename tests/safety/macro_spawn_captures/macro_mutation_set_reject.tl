(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-set-local) : Expr
  `(let
    [x : i64 1]
    (ti.spawn
      (lambda () : i64
        (set! x 2)
        x))))

(define (main) : i64
  (match (spawn-set-local)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))