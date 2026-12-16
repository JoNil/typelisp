;; #11751: the same stored into a global.
(import stdlib.arena)
(import stdlib.string)

(define (f [s : String]) : String
  s)

(define gs : String
  "")

(define (lend [a : arena.Arena]) : unit
  (set! gs (f (in-arena a (string.append "x" "y")))))

(define (main) : i64
  (let
    [a (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length (string.append gs "x"))))