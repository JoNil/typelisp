;; #11558: a function value given to a callee stores the handle.
(import stdlib.arena)
(import stdlib.string)

(define g : arena.Arena
  (arena.make))

(define (use-g) : i64
  (in-arena g (string.string-length (string.append "ab" "cd"))))

(define (stash [a : arena.Arena]) : unit
  (set! g a))

(define (ap [f : (-> arena.Arena unit)] [a : arena.Arena]) : unit
  (f a))

(define (main) : i64
  (let
    [o (arena.make)]
    (ap stash o)
    (arena.destroy-safe! o)
    (use-g)))