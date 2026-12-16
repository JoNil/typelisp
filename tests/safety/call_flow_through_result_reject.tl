;; #11751: a callee returns its by-value argument, allocated in a lent arena.
(import stdlib.arena)
(import stdlib.string)

(define (f [s : String]) : String
  s)

(define (lend [a : arena.Arena]) : String
  (f (in-arena a (string.append "x" "y"))))

(define (main) : i64
  (let
    [a (arena.make)]
    [s (lend a)]
    (arena.destroy-safe! a)
    (string.string-length (string.append s "x"))))