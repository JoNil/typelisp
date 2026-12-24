;; The function value that cleans up a field is set far down the calls of another function.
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

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup hook)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([f (File 1) drop-file]) unit)))

(define (s6) : unit
  (set! hook store))

(define (s5) : unit
  (s6))

(define (s4) : unit
  (s5))

(define (s3) : unit
  (s4))

(define (s2) : unit
  (s3))

(define (s1) : unit
  (s2))

(define (feed2 [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (s1)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (feed2 (& a))
    (arena.destroy-safe! a))
  (with-arena
    z
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "")
        42
        7))))