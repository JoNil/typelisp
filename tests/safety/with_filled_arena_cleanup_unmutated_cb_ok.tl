;; An unmutated with callback resource initialized to a non-keeping function stays accepted inside in-arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [s : String]) : unit
  (set! saved s))

(define (nop [_s : String]) : unit
  unit)

(define (run-with [f : (-> String unit)]) : unit
  (f (string.append "aaaaaaaa" "bbbbbbbb")))

(define (work [a : (& arena.Arena)]) : unit
  (in-arena (deref a) (with ([k nop run-with]) unit)))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  (keep "ok")
  (if (string.string=? (& saved) "ok")
    42
    1))