(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-replace-local) : Expr
  `(let
    [x : i64 1]
    (ti.spawn
      (lambda () : i64
        (replace! x 2)))))

(define (main) : i64
  (match (spawn-replace-local)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))