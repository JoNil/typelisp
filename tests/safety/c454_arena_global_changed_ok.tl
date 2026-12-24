;; `c454_arena_global_changed_reject` where the local does not change.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.current))
(define g : arena.Arena
  (arena.current))

(defstruct H
  (a arena.Arena)
  (n i64))

(define gs : H
  (H (arena.current) 0))

(define (cur) : arena.Arena
  (arena.current))

(define (put2 [p : (&mut arena.Arena)] [v : arena.Arena]) : unit
  (set! (deref p) v))

(define (store-it) : unit
  (in-arena
    home
    (let
      [s (arena.current)]
      (set! g s))))

(define (job) : unit
  (store-it)
  (in-arena g (keep)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))