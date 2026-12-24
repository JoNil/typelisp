;; The cleanup function of a `with` is a local.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define home : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (none [fd : i64]) : unit
  unit)

(define (none2 [fd : i64]) : unit
  unit)

(define (use [b : bool]) : unit
  (let
    [f
      (if b
        none
        none2)]
    (with ([n 1 f]) unit)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (use true)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  (with-arena
    z
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "")
        42
        7))))