;; #9846 sibling: `peek-ref` returns the reference it is given and allocates
;; nothing in `owner`, so a value from before the phase is still there.
(import stdlib.arena)
(import stdlib.string)

(define (peek-ref [_a : (arena.Arena r)] [s : (& r str)]) : (& r str)
  s)

(define (main) : i64
  (let
    [owner (arena.make)]
    [pre (in-arena owner (string.append "a" "b"))]
    [p (arena.phase owner)]
    [v (peek-ref owner (& pre))]
    (arena.rewind-safe! p)
    (if (string.eq v "ab")
      42
      7)))