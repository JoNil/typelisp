;; A with binding filled with arena content is accepted when its cleanup does not keep it.
(import stdlib.arena)
(import stdlib.string)

(define (nop [_t : String]) : unit
  unit)

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with ([k "x" nop]) (set! k (fill (& a))))
    (arena.destroy-safe! a))
  42)