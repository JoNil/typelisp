;; A with binding filled through a local mutable borrow alias cannot reach a keeping cleanup.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(defstruct Cell
  (t String))

(define (cl [c : Cell]) : unit
  (set! saved c.t))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (work [a : (& arena.Arena)]) : unit
  (with
    ([k (Cell "x") cl])
    (let
      [p (&mut k)]
      (set! p.t (fill a)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  0)