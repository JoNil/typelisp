;; #9262: match-bound atomic arena passed to an :invalidate helper whose later
;; argument spawns a thread using the arena must still run release checks.
(import stdlib.thread)
(import (thread.handle i64) as ti)
(import stdlib.arena)
(import stdlib.string)

(define (release [owner : (arena.Arena r) (:invalidate r)] [extra : i64]) : i64
  (arena.destroy-safe! owner)
  extra)

(define (main) : i64
  (match (arena.make-atomic)
    [owner
      (let
        [text (in-arena owner (string.append "owned" "-text"))]
        (release
          owner
          (match (ti.spawn
            (lambda () : i64
              (string-length text)))
            [(ti.I64SpawnOk _) 42]
            [(ti.I64SpawnErr _) 1])))]))