;; #11751: the same through a function parameter.
(import stdlib.arena)
(import stdlib.string)

(define (f [s : String]) : String
  s)

(define (lend [a : arena.Arena] [k : (-> String String)]) : String
  (k (in-arena a (string.append "x" "y"))))

(define (main) : i64
  (let
    [a (arena.make)]
    [s (lend a f)]
    (arena.destroy-safe! a)
    (string.string-length (string.append s "x"))))