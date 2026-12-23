;; #12717: a view of arena storage joined with an arena value of the same type,
;; in the scrutinee of a `match`. Lowering relies on this error (`lower-view?`): it has one answer for
;; the join, a value, and a view passed on as one loses its writes.
(import stdlib.arena)

(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defenum E
  (A M)
  (B i64 i64))

(defstruct G
  (e E)
  (z i64))

(define (mk [n : i64]) : M
  (M n 2 3 (box n)))

(define (go [a : (& (arena.Arena x))] [c : bool]) : i64
  (let
    [g (in-arena a (G (E.A (mk 1)) 0))]
    [o (in-arena a (E.A (mk 5)))]
    [r (& g)]
    (match (if c
      r.e
      o)
      [(E.A m) m.a]
      [(E.B _ _) 3])))

(define (main) : i64
  (let
    [a (arena.make)]
    (go (& a) true)))