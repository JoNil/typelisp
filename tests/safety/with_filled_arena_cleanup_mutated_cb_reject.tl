;; A with callback resource mutated to a keeping function inside in-arena cannot store an allocation from that arena.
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
  (in-arena (deref a) (with ([k nop run-with]) (set! k keep))))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  0)