(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-box) : Expr
  `(let
    [b : (Box i64) (box 42)]
    (ti.spawn
      (lambda () : i64
        (deref b)))))

(define (main) : i64
  (match (spawn-box)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))