(import stdlib.thread)
(import (thread.handle i64) as ti)

(define (close-handle [_h : i64]) : unit
  unit)

(defmacro (spawn-with-owner) : Expr
  `(with
    ([r 7 close-handle])
    (match (ti.spawn
      (lambda () : i64
        r))
      [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _) -2])))

(define (main) : i64
  (spawn-with-owner))