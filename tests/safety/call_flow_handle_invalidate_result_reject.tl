;; #11558: a callee returns the handle of an `:invalidate` parameter.
(import stdlib.arena)
(import stdlib.string)

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (rel [o : (arena.Arena r) (:invalidate r)]) : i64
  (let
    [b (id o)]
    (arena.destroy-safe! o)
    (use b)))

(define (main) : i64
  (rel (arena.make)))