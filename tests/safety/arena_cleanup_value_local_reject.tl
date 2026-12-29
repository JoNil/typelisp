;; #12938: local `if` cleanup function value that may store into a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (none [fd : i64]) : unit
  unit)

(define (store [fd : i64]) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (use [b : bool]) : unit
  (let
    [f
      (if b
        store
        none)]
    (with ([n 1 f]) unit)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (use true)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  42)