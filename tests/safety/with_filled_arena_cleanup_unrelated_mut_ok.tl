;; An unrelated mutable borrow storing arena content into another local must not taint an unborrowed with binding.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(defstruct Cell
  (t String))

(define (cl [s : String]) : unit
  (set! saved s))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (work [a : (& arena.Arena)]) : unit
  (let
    [c (Cell "x")]
    [p (&mut c)]
    (set! p.t (fill a)))
  (with ([k "safe" cl]) unit)
  (with ([k "safe" cl]) (set! k "also-safe")))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  (if (string.string=? (& saved) "also-safe")
    42
    1))