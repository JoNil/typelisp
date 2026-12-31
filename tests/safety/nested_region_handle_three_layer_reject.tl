;; #12864: three-layer nested-tagged handle `(in p (in p (in p (&mut p V))))`
;; must reject conflicting mutation through a call while borrowed.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (eat [_o : (& (arena.Arena p))] [v : (in p (&mut p V))]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (go [o : (& (arena.Arena p))] [a : (in p (in p (in p (&mut p V))))]) : i64
  (match (& (deref a))
    [(A s)
      (begin
        (eat o a)
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  0)