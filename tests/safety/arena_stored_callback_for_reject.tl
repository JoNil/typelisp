;; #12789: stored callbacks in a slice handed to a runner inside a `for` loop.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (runs [f : (-> unit)]) : unit
  (f))

(define (all [fs : (& r (Slice (-> unit)))]) : unit
  (for [f fs]
    (runs (deref f))))

(define (step [a : (& q arena.Arena)] [fs : (& r (Slice (-> unit)))]) : unit
  (in-arena (deref a) (all fs)))

(define (main) : i64
  (let
    [xs : (Array (-> unit) 2) (array keep keep)]
    [a (arena.make)]
    (step (& a) (slice-view (& xs) 0 2))
    (arena.destroy-safe! a))
  42)