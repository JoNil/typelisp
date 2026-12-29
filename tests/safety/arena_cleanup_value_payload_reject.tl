;; #12938: enum payload cleanup function value with a storing function of the same signature.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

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
  42)