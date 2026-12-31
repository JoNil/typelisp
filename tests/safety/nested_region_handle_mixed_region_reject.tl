;; #12864: mixed-region nested-tagged handle `(in q (in p (&mut p V)))`
;; must reject conflicting mutation through a call while borrowed.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (eat
  [_o1 : (& (arena.Arena q))]
  [_o2 : (& (arena.Arena p))]
  [v : (in q (in p (&mut p V)))]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (go
  [o1 : (& (arena.Arena q))]
  [o2 : (& (arena.Arena p))]
  [a : (in q (in p (&mut p V)))]) : i64
  (match (& (deref a))
    [(A s)
      (begin
        (eat o1 o2 a)
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  0)