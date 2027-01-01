;; #9262 positive: a parameter region tag on a function value returning a plain
;; `SpawnResult` (zero spawned threads) must not trigger E0212 on destroy.
(import stdlib.thread)
(import (thread.handle i64) as ti)
(import stdlib.arena)
(import stdlib.string)

(define (run
  [_o : (& a (arena.Arena r))]
  [f : (-> (in r String) ti.SpawnResult)]
  [s : (in r String)]) : i64
  (match (f s)
    [(ti.I64SpawnErr _) 42]
    [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]))

(define (main) : i64
  (let
    [owner (arena.make-atomic)]
    [s (in-arena owner (string.copy "none"))]
    [f
      (lambda ([_s : (in owner String)]) : ti.SpawnResult
        (ti.I64SpawnErr "none"))]
    [r : i64 (run (& owner) f s)]
    (arena.destroy-safe! owner)
    r))