;; #11558: the owner is an `:invalidate` parameter, and a callee stores its handle.
(import stdlib.arena)
(import stdlib.string)

(define g : arena.Arena
  (arena.make))

(define (stash [a : arena.Arena]) : unit
  (set! g a))

(define (rel [o : (arena.Arena r) (:invalidate r)]) : unit
  (stash o)
  (arena.destroy-safe! o))

(define (main) : i64
  (rel (arena.make))
  (in-arena g (string.string-length (string.append "ab" "cd"))))