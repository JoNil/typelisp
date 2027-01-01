(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (read-v [v : (& a V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B a b) (+ a b)]))

(define (launder
  [_o : (&mut r (arena.Arena b))]
  [f : (-> (in b (Box V)) i64)]
  [v : (Box V)]) : i64
  (let
    [g0
      (lambda ([_x : (Box V)]) : i64
        0)]
    [arr (array g0 f)]
    ((array-ref arr 1) v)))

(define (main) : i64
  (let
    [a2 (arena.make-atomic)]
    [f
      (lambda ([x : (in a2 (Box V))]) : i64
        (match (ti.spawn
          (lambda () : i64
            (read-v (& (deref x)))))
          [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]
          [(ti.I64SpawnErr _) -1]))]
    (launder (&mut a2) f (box (V.A (S (box 7) 1))))))