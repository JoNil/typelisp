;; The cleanup function of a field is a function value; a storing function has a different type.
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

(define (store) : unit
  (keep))

(define hook : (-> i64 unit)
  none)
(define other : (-> unit)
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
  (with-arena
    z
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "")
        42
        7))))