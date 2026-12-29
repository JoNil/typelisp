;; The cleanup function of a `with` and of a field is a C function.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define home : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(unsafe
  (extern (c-close [fd : i64]) : unit (:symbol "tl_arena_poison_enable") (:safe)))

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup c-close)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([f (File 1) drop-file] [n 1 c-close]) unit)))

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