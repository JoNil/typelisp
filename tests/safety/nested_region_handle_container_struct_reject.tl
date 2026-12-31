;; #12864: a struct holding a nested-tagged handle must reject mutation while borrowed.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct WrapH
  (:lifetimes p)
  (h (in p (in p (&mut p V)))))

(define (eat [_o : (& (arena.Arena p))] [v : (in p (&mut p V))]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (go [o : (& (arena.Arena p))] [w : (WrapH p)]) : i64
  (let
    [a w.h]
    (match (& (deref a))
      [(A s)
        (begin
          (eat o a)
          (deref s.n))]
      [_ 90])))

(define (main) : i64
  0)