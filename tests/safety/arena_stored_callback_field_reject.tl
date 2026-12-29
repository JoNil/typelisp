;; #12789: stored callback handed on to a runner inside an arena reached by handle.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(defstruct Line
  (run (-> unit))
  (n i64))

(define (runs [f : (-> unit)]) : unit
  (f))

(define (mid [l : (& r Line)]) : unit
  (runs l.run))

(define (step [a : (& q arena.Arena)] [l : (& r Line)]) : unit
  (in-arena (deref a) (mid l)))

(define (main) : i64
  (let
    [l (Line keep 1)]
    [a (arena.make)]
    (step (& a) (& l))
    (arena.destroy-safe! a))
  42)