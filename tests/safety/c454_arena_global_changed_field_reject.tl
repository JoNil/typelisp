;; The handle is put into a field of a new struct.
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
  (let
    [c (arena.current)]
    (in-arena
      home
      (let
        [j (H (arena.current) 1)]
        (set! j.a c)
        (set! gs j)))))

(define (job) : unit
  (store-it)
  (in-arena gs.a (keep)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))