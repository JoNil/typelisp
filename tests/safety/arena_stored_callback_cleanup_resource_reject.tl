;; #12789 + #12938: callback resource invoked by its cleanup function inside an arena.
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

(define (step [a : (& q arena.Arena)] [l : (& r Line)]) : unit
  (in-arena (deref a) (with ([f l.run runs]) unit)))

(define (main) : i64
  (let
    [l (Line keep 1)]
    [a (arena.make)]
    (step (& a) (& l))
    (arena.destroy-safe! a))
  42)