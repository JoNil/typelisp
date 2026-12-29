;; #12789: stored callback taking an arena handle that stores an allocation of that arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(defstruct Line
  (run (-> (& u arena.Arena) unit))
  (n i64))

(define (runs [f : (-> (& u arena.Arena) unit)]) : unit
  (let
    [c : arena.Arena (arena.current)]
    (f (& c))))

(define (mid [l : (& r Line)]) : unit
  (runs l.run))

(define (keep-in [a : (& r arena.Arena)]) : unit
  (in-arena (deref a) (set! saved (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (step [a : (& q arena.Arena)] [l : (& r Line)]) : unit
  (in-arena (deref a) (mid l)))

(define (main) : i64
  (let
    [l (Line keep-in 1)]
    [a (arena.make)]
    (step (& a) (& l))
    (arena.destroy-safe! a))
  42)