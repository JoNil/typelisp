(import stdlib.arena)
(import stdlib.string)

(defmacro (ordinary-alias-uaf) : Expr
  `(let
    [a (arena.make)]
    [s (in-arena a (string.append "hello" "world"))]
    [b a]
    (arena.destroy-safe! b)
    (string.string-length s)))

(define (main) : i64
  (ordinary-alias-uaf))