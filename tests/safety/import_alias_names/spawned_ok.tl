;; A spawned task calls through the alias.
(import stdlib.thread)
(import (thread.handle i64) as ti)
(import quiet as writer)
(import uses_writer)

(define (main) : i64
  (match (ti.spawn
    (lambda () : i64
      (writer.f)))
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) 1)]
    [(ti.I64SpawnErr _) 2]))