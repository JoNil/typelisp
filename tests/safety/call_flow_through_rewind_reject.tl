;; #11751: the same ended by a rewind.
(import stdlib.arena)
(import stdlib.string)

(define (f [s : String]) : String
  s)

(define (lend [a : arena.Arena]) : String
  (f (in-arena a (string.append "x" "y"))))

(define (main) : i64
  (let
    [a (arena.make)]
    [p (arena.phase a)]
    [s (lend a)]
    (arena.rewind-safe! p)
    (string.string-length (string.append s "x"))))