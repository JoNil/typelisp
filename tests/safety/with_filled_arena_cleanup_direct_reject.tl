;; A with binding filled in its body with arena content cannot reach a cleanup that directly stores it in a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (cl [t : String]) : unit
  (set! saved t))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with ([k "x" cl]) (set! k (fill (& a))))
    (arena.destroy-safe! a))
  0)