(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-inner-ptr) : Expr
  `(let
    [x : (Ptr i64) (ptr-null : (Ptr i64))]
    (ti.spawn
      (lambda () : i64
        (if (ptr-null? x)
          42
          1)))))

(define (main) : i64
  (let
    [x : i64 10]
    (match (spawn-inner-ptr)
      [(ti.I64SpawnOk h) (+ x (ti.join-value-or (ti.join h) -1))]
      [(ti.I64SpawnErr _) -2])))