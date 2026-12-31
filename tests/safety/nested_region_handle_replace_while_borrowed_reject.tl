;; #12864: direct `replace!` through a nested-tagged handle while borrowed must be rejected.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (go [_o : (& (arena.Arena p))] [a : (in p (in p (&mut p V)))]) : i64
  (match (& (deref a))
    [(A s)
      (let
        [_old (replace! (deref a) (V.B 1234567 1))]
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  0)