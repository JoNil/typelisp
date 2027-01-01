(import stdlib.arena)
(import stdlib.string)

(defmacro (ordinary-alias-ok) : Expr
  `(let
    [a (arena.make)]
    [b a]
    [len : i64
      (in-arena b (string.string-length (string.append "hello" "world")))]
    (arena.destroy-safe! b)
    (+ 32 len)))

(define (main) : i64
  (ordinary-alias-ok))