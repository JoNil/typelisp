;; #12967 safe twin: a local unescaped `arena.make` owner can take a phase,
;; call a function allocating in an unrelated global arena, and rewind safely.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define g : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (h) : unit
  (in-arena g (keep)))

(define (go) : unit
  (let
    [a (arena.make)]
    [p (arena.phase a)]
    (h)
    (arena.rewind-safe! p)
    (arena.destroy-safe! a)))

(define (main) : i64
  (go)
  (let
    [_t (in-arena g (string.append "XXXXXXXX" "YYYYYYYY"))]
    (if (string.string=? saved "aaaaaaaabbbbbbbb")
      0
      7)))