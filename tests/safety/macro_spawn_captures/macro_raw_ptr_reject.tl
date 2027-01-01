(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-null-ptr) : Expr
  `(let
    [p : (Ptr i64) (ptr-null : (Ptr i64))]
    (ti.spawn
      (lambda () : i64
        (if (ptr-null? p)
          42
          1)))))

(define (main) : i64
  (match (spawn-null-ptr)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))