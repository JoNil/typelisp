(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (main) : i64
  (let
    [a2 (arena.make-atomic)]
    [f1
      (lambda ([v : (in a2 (Box V))]) : i64
        (let
          [h
            (ti.spawn
              (lambda () : i64
                (match (deref v)
                  [(A s) (deref s.n)]
                  [_ 0])))]
          (match h
            [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]
            [(ti.I64SpawnErr _) -1])))]
    [f2
      (lambda ([_v : (Box V)]) : i64
        0)]
    [_ (array f2 f1)]
    0))