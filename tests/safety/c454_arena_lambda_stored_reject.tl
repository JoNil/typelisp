;; #12796: a lambda written inside an `in-arena` allocates where it is called.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (nop) : unit
  unit)

(define on-line : (-> unit)
  nop)

(define (job) : unit
  (on-line))

(define (main) : i64
  (in-arena
    home
    (set!
      on-line
      (lambda () : unit
        (keep))))
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))