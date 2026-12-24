;; A local bound to a global's handle is overwritten through `&mut`.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (put [p : (&mut arena.Arena)]) : unit
  (set! (deref p) (arena.current)))

(define (job) : unit
  (let
    [h home]
    (put (&mut h))
    (in-arena h (keep))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))