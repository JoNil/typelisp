;; #13263: replace! on a bare-annotated atomic arena owner local must not swap
;; in an ordinary arena while keeping the atomic-owner proof.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    (let
      [_ (replace! a (arena.make))]
      (match (ti.spawn
        (lambda () : i64
          (with-escape a (string.string-length (string.append "a" "b")))))
        [(ti.I64SpawnErr _) 1]
        [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]))))