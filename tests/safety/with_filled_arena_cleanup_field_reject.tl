;; A with struct binding whose field is filled with arena content cannot reach a cleanup that keeps that field.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [v : String]) : unit
  (set! saved v))

(define sink : (-> String unit)
  keep)

(defstruct Holder
  (t String))

(define (cl [h : Holder]) : unit
  (sink h.t))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with ([k (Holder "x") cl]) (set! k.t (fill (& a))))
    (arena.destroy-safe! a))
  0)