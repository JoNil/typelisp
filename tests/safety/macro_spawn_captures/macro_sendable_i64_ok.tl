(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-sendable [v : Expr]) : Expr
  `(let
    [n : i64 ,v]
    (ti.spawn
      (lambda () : i64
        (+ n 2)))))

(define (main) : i64
  (match (spawn-sendable 40)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))