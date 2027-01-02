;; A with binding whose field is filled through a local mutable borrow alias cannot reach a keeping cleanup.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(defstruct Inner
  (s String))

(defstruct Outer
  (inner Inner))

(define (cl [o : Outer]) : unit
  (set! saved o.inner.s))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (work [a : (& arena.Arena)]) : unit
  (with
    ([k (Outer (Inner "x")) cl])
    (let
      [p (&mut k.inner)]
      (set! p.s (fill a)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  0)