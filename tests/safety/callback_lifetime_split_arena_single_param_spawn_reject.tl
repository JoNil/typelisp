(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (run-on-a1
  [_a : (& r (arena.Arena b1))]
  [f : (-> (in b1 (Box V)) i64)]
  [v : (in b1 (Box V))]) : i64
  (f v))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [a2 (arena.make-atomic)]
    [f2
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
    [b1 (in-arena a1 (box (V.A (S (box 7) 1))))]
    (run-on-a1 (& a1) f2 b1)))