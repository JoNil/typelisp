;; #12864: a nested-tagged handle cannot be used after its arena is destroyed (E0208).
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

(define (mk [o : (& (arena.Arena p))]) : (in p (&mut p V))
  (let
    [b (in-arena o (box (V.A (S (box 7) 1))))]
    (&mut (deref b))))

(define (main) : i64
  (let
    [o (arena.make)]
    [a (wrap (& o) (mk (& o)))]
    (arena.destroy-safe! o)
    (match (& (deref a))
      [(A s) (deref s.n)]
      [_ 90])))