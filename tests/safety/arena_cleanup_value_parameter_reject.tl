;; #12938: parameter cleanup function value that stores into a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (store [fd : i64]) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (use [f : (-> i64 unit)]) : unit
  (with ([n 1 f]) unit))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (use store)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  42)