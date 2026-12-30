;; #12864: an enum holding a nested-tagged handle must reject mutation while borrowed.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defenum OptH
  (:lifetimes p)
  (Some (in p (in p (&mut p V))))
  (None))

(define (eat [_o : (& (arena.Arena p))] [v : (in p (&mut p V))]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (go [o : (& (arena.Arena p))] [e : (OptH p)]) : i64
  (match e
    [(OptH.Some a)
      (match (& (deref a))
        [(A s)
          (begin
            (eat o a)
            (deref s.n))]
        [_ 90])]
    [(OptH.None) 0]))

(define (main) : i64
  0)