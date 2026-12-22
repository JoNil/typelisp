;; #12645: the spawn of a generated instance is no value.
(import stdlib.thread)
(import (thread.handle i64) as t)

(define (main) : i64
  (let
    [f t.spawn]
    (match (f
      (lambda () : i64
        1))
      [(t.I64SpawnOk h) (t.join-value-or (t.join h) 0)]
      [(t.I64SpawnErr _) 2])))