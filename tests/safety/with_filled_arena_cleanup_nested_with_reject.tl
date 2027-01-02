;; An outer with binding filled from inside a nested with body cannot reach a cleanup that keeps it.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [v : String]) : unit
  (set! saved v))

(define sink : (-> String unit)
  keep)

(define (cl [t : String]) : unit
  (sink t))

(define (nop [_t : String]) : unit
  unit)

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with
      ([outer "x" cl])
      (with ([inner "y" nop]) (set! inner "z") (set! outer (fill (& a)))))
    (arena.destroy-safe! a))
  0)