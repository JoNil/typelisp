(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (with-safe-x-spawn [body : Expr]) : Expr
  `(let
    [x : i64 7]
    (ti.spawn
      (lambda () : i64
        (+ x ,body)))))

(define (main) : i64
  (let
    [x : (Ptr i64) (ptr-null : (Ptr i64))]
    (match (with-safe-x-spawn
      (if (ptr-null? x)
        35
        1))
      [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _) -2])))