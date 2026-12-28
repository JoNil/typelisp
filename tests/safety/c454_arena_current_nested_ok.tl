;; `c454_arena_current_nested_reject` where nothing of the arena is kept.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (copy [p : (& arena.Arena)]) : arena.Arena
  (deref p))

(define (lit) : unit
  (set! saved "aaaaaaaabbbbbbbb"))

(define (main) : i64
  (let
    [a (arena.make)]
    [c (copy (& a))]
    (in-arena c (in-arena (arena.current) (string.append "a" "b") (lit)))
    (arena.destroy-safe! a))
  (let
    [b (arena.make)]
    (in-arena
      b
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? saved "aaaaaaaabbbbbbbb")
          42
          7)))))