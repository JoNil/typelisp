;; #12864 / #12805: a nested-tagged arena box `(in p (in p (Box V)))` cannot be
;; moved into a mutating call while a borrow of its contents is live.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (eat [_o : (& (arena.Arena p))] [b : (in p (Box V))]) : unit
  (set! (deref b) (V.B 1234567 1)))

(define (go [o : (& (arena.Arena p))] [a : (in p (in p (Box V)))]) : i64
  (match (& (deref a))
    [(V.A s)
      (begin
        (eat o a)
        (deref s.n))]
    [_ 90]))

(define (wrap [o : (& (arena.Arena p))] [b : (in p (Box V))]) : (in
    p
    (in p (Box V)))
  (in-arena o b))

(define (main) : i64
  (let
    [o (arena.make)]
    [b (in-arena (& o) (box (V.A (S (box 42) 1))))]
    (go (& o) (wrap (& o) b))))