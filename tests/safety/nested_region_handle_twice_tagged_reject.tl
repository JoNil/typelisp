;; #12864: a twice-tagged arena handle `(in p (in p (&mut p V)))` cannot be
;; written through via a call while a shared borrow of its target is live.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (wrap [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : (in
    p
    (in p (&mut p V)))
  (in-arena o h))

(define (eat [_o : (& (arena.Arena p))] [v : (in p (&mut p V))]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (go [o : (& (arena.Arena p))] [a : (in p (in p (&mut p V)))]) : i64
  (match (& (deref a))
    [(A s)
      (begin
        (eat o a)
        (deref s.n))]
    [_ 90]))

(define (mk [o : (& (arena.Arena p))]) : (in p (&mut p V))
  (let
    [b (in-arena o (box (V.A (S (box 7) 1))))]
    (&mut (deref b))))

(define (main) : i64
  (let
    [o (arena.make)]
    (go (& o) (wrap (& o) (mk (& o))))))