(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-hygienic-x) : Expr
  `(let
    [x : i64 21]
    (ti.spawn
      (lambda () : i64
        x))))

(define (main) : i64
  (let
    [x : (Ptr i64) (ptr-null : (Ptr i64))]
    [a : i64
      (match (spawn-hygienic-x)
        [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
        [(ti.I64SpawnErr _) -2])]
    [b : i64
      (let
        [x : i64 21]
        (match (ti.spawn
          (lambda () : i64
            x))
          [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
          [(ti.I64SpawnErr _) -2]))]
    (if (ptr-null? x)
      (+ a b)
      -3)))