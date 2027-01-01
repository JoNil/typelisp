(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-expr [body : Expr]) : Expr
  `(ti.spawn
    (lambda () : i64
      ,body)))

(defmacro (nested-spawn-ptr) : Expr
  `(let
    [p : (Ptr i64) (ptr-null : (Ptr i64))]
    (spawn-expr
      (if (ptr-null? p)
        42
        1))))

(define (main) : i64
  (match (nested-spawn-ptr)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))