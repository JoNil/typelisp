;; #12938: field cleanup global hook mutated to storing function (must not hang and must reject).
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (none [fd : i64]) : unit
  unit)

(define (store [fd : i64]) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define hook : (-> i64 unit)
  none)

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup hook)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([f (File 1) drop-file]) unit)))

(define (main) : i64
  (set! hook store)
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  42)