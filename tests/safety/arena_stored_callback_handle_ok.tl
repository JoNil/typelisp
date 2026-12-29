;; #12789 safe twin: stored callback taking an arena handle that does not store.
(import stdlib.arena)
(import stdlib.string)

(defstruct Line
  (run (-> (& u arena.Arena) unit))
  (n i64))

(define (runs [f : (-> (& u arena.Arena) unit)]) : unit
  (let
    [c : arena.Arena (arena.current)]
    (f (& c))))

(define (mid [l : (& r Line)]) : unit
  (runs l.run))

(define (look [a : (& r arena.Arena)]) : unit
  unit)

(define (step [a : (& q arena.Arena)] [l : (& r Line)]) : unit
  (in-arena (deref a) (mid l)))

(define (main) : i64
  (let
    [l (Line look 1)]
    [a (arena.make)]
    (step (& a) (& l))
    (arena.destroy-safe! a))
  42)