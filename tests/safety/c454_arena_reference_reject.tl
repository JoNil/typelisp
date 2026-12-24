;; #12852, 2: a reference to the handle, used inside an `in-arena` over another arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (via [p : (& arena.Arena)]) : unit
  (in-arena (deref p) (keep)))

(define (job) : unit
  (let
    [o (arena.current)]
    (in-arena home (via (& o)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))