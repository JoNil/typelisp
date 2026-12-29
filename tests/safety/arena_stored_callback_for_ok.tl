;; #12789 safe twin: callbacks in a slice/if/let handed to a runner do not store.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(define cnt : i64
  0)

(define (count) : unit
  (set! cnt (+ cnt 1)))

(define (nop) : unit
  unit)

(defstruct Line
  (run (-> unit))
  (n i64))

(define (runs [f : (-> unit)]) : unit
  (f))

(define (all [fs : (& r (Slice (-> unit)))]) : unit
  (for [f fs]
    (runs (deref f))))

(define (pick [l : (& r Line)]) : unit
  (runs
    (if (> l.n 0)
      l.run
      nop)))

(define (step
  [a : (& q arena.Arena)]
  [fs : (& r (Slice (-> unit)))]
  [l : (& s Line)]) : unit
  (in-arena (deref a) (all fs) (pick l)))

(define (main) : i64
  (let
    [xs : (Array (-> unit) 2) (array count count)]
    [l (Line count 1)]
    [a (arena.make)]
    (step (& a) (slice-view (& xs) 0 2) (& l))
    (arena.destroy-safe! a))
  (if (= cnt 3)
    42
    7))