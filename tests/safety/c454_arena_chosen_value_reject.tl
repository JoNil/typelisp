;; An `if` gives a value from outside.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (job) : unit
  (let
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (set!
        saved
        (if (> 1 0)
          o
          "x")))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))