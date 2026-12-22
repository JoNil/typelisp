;; #12474: a spawned task writes data moved into it; it may write a local instead.
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (main) : i64
  (let
    [s (Wide 1 2 3 4)]
    (match (ti.spawn
      (lambda () : i64
        (set! s.a 9)
        s.a))
      [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _) -1])))