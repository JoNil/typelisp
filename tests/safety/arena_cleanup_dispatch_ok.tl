;; Twin of `arena_cleanup_dispatch_reject`: it stores what it allocates in a global's arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define home : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (narrow [fd : i64]) : unit
  (in-arena home (keep)))

(define (wide [fd : i64]) : unit
  (in-arena home (keep)))

(defdispatch closer (scalar narrow) (avx2 wide))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([n 1 closer]) unit)))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  (with-arena
    z
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))