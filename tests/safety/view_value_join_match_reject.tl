;; #12717: a view of arena storage joined with an arena value of the same type,
;; in a `match`. Lowering relies on this error (`lower-view?`): it has one answer for
;; the join, a value, and a view passed on as one loses its writes.
(import stdlib.arena)

(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (z i64))

(define (mk [n : i64]) : M
  (M n 2 3 (box n)))

(define (go [a : (& (arena.Arena x))] [k : i64]) : i64
  (let
    [g (in-arena a (G (mk 1) 0))]
    [o (in-arena a (mk 5))]
    [r (& g)]
    [v
      (match k
        [1 r.m]
        [_ o])]
    v.a))

(define (main) : i64
  (let
    [a (arena.make)]
    (go (& a) 1)))