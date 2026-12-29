;; #12938: field cleanup function value with a storing function of the same signature.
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

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup hook)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([f (File 1) drop-file]) unit)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  42)