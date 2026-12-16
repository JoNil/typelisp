;; #9846 sibling: a reference a helper returns to a value of the phase ends with
;; it at `arena.rewind-safe!`.
(import stdlib.arena)
(import stdlib.string)

(define (peek-ref [_a : (arena.Arena r)] [s : (& r str)]) : (& r str)
  s)

(define (main) : i64
  (let
    [owner (arena.make)]
    [p (arena.phase owner)]
    [pre (in-arena owner (string.append "a" "b"))]
    [v (peek-ref owner (& pre))]
    (arena.rewind-safe! p)
    (if (string.eq v "ab")
      42
      7)))