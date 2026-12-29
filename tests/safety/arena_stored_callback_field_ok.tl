;; #12789 safe twin: stored callback handed on to a runner does not store an allocation.
(import stdlib.arena)
(import stdlib.string)

(define cnt : i64
  0)

(define (count) : unit
  (set! cnt (+ cnt 1)))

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
    [l (Line count 1)]
    [a (arena.make)]
    (step (& a) (& l))
    (arena.destroy-safe! a))
  (if (= cnt 1)
    42
    7))