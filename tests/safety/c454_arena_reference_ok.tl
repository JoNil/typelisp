;; `c454_arena_reference_reject` where the other arena is all that is used.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (length [p : (& arena.Arena)]) : i64
  (in-arena (deref p) (string.string-length (string.append "a" "b"))))

(define total : i64
  0)

(define (job) : unit
  (let
    [o (arena.current)]
    (in-arena home (keep) (set! total (length (& o))))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))