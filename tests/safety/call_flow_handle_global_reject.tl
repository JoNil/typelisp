;; #11558: a callee stores the handle of an arena in a global.
(import stdlib.arena)
(import stdlib.string)

(define g : arena.Arena
  (arena.make))

(define (use-g) : i64
  (in-arena g (string.string-length (string.append "ab" "cd"))))

(define (stash [a : arena.Arena]) : unit
  (set! g a))

(define (main) : i64
  (let
    [o (arena.make)]
    (stash o)
    (arena.destroy-safe! o)
    (use-g)))