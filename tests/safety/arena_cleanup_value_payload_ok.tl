;; The cleanup function of an enum payload is a function value, and a function that stores has its type.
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

(define (store [fd : i64]) : unit
  (keep))

(define hook : (-> i64 unit)
  none)
(define other : (-> i64 unit)
  store)

(defenum Slot
  (:cleanup drop-slot)
  (Empty)
  (Full i64 (:cleanup hook)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([s (Full 1) drop-slot]) unit)))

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