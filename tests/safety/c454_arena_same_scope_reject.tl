;; #12852, 8: the scope and the handle are in one function.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (cur) : arena.Arena
  (arena.current))

(define (via [p : (& arena.Arena)]) : unit
  (in-arena (deref p) (keep)))

(define (main) : i64
  (with-arena
    z
    (let
      [o (cur)]
      (via (& o))))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))